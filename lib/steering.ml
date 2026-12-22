let ( let* ) = Result.bind

let max_pending_queue = 32

type message = {
  message : string;
  content : Yojson.Basic.t;
}

type kind = Steering | Follow_up

type t = {
  mutable accepting : bool;
  mutable steering : message list;
  mutable follow_up : message list;
}

let create ~accepting = { accepting; steering = []; follow_up = [] }
let accepting queue = queue.accepting
let set_accepting queue accepting = queue.accepting <- accepting
let snapshot queue = List.length queue.steering, List.length queue.follow_up

let pending_contents queue =
  List.map (fun queued -> queued.content) (queue.steering @ queue.follow_up)

let queue_length queue kind =
  match kind with
  | Steering -> List.length queue.steering
  | Follow_up -> List.length queue.follow_up

let enqueue queue kind queued commit =
  if not queue.accepting then
    Error "prompt is ending; steering queue is closed"
  else if queue_length queue kind >= max_pending_queue then
    let name = match kind with Steering -> "steering" | Follow_up -> "follow-up" in
    Error (Printf.sprintf "%s queue exceeds %d messages" name max_pending_queue)
  else
    let* () = commit () in
    (match kind with
     | Steering -> queue.steering <- queue.steering @ [queued]
     | Follow_up -> queue.follow_up <- queue.follow_up @ [queued]);
    Ok ()

let clear queue =
  let steering = queue.steering in
  let follow_up = queue.follow_up in
  queue.steering <- [];
  queue.follow_up <- [];
  List.map (fun queued -> queued.message) steering,
  List.map (fun queued -> queued.message) follow_up

let drain queue ~include_follow_up ~final_turn ~append () =
  let steering = ref queue.steering in
  let follow_up = ref queue.follow_up in
  let selected_kind, selected =
    if include_follow_up && !steering = [] then
      if !follow_up <> [] then Follow_up, !follow_up else Steering, []
    else Steering, !steering
  in
  if final_turn then (
    queue.accepting <- false;
    Ok (selected <> []))
  else
    let had_messages = selected <> [] in
    let rec deliver = function
      | [] -> Ok ()
      | content :: rest -> (
        match append content with
        | Error error -> Error error
        | Ok () ->
          (match selected_kind with
           | Steering -> steering := List.tl !steering
           | Follow_up -> follow_up := List.tl !follow_up);
          deliver rest)
    in
    let result =
      try deliver (List.map (fun queued -> queued.content) selected)
      with exn -> Error (Printexc.to_string exn)
    in
    queue.steering <- !steering;
    queue.follow_up <- !follow_up;
    (* An empty follow-up drain is the final empty drain before settlement;
       closing here prevents a late message from being stranded. *)
    if include_follow_up && not had_messages then queue.accepting <- false;
    match result with
    | Error error -> Error error
    | Ok () -> Ok had_messages
