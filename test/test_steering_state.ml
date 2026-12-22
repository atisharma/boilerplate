module Steering = Ocaml_agent.Steering

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let message text = { Steering.message = text; content = `String text }

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let enqueue queue kind text =
  ok (Steering.enqueue queue kind (message text) (fun () -> Ok ()))

let test_nonfinal_empty_drain_closes_acceptance () =
  let queue = Steering.create ~accepting:true in
  let appended = ref [] in
  let result =
    Steering.drain queue ~include_follow_up:true ~final_turn:false
      ~append:(fun content ->
          appended := !appended @ [content];
          Ok ())
      ()
  in
  assert (result = Ok false);
  assert (!appended = []);
  assert (not (Steering.accepting queue));
  let committed = ref false in
  match
    Steering.enqueue queue Steering.Steering (message "late") (fun () ->
        committed := true;
        Ok ())
  with
  | Ok () -> failwith "enqueue succeeded after final drain"
  | Error error ->
    assert (error = "prompt is ending; steering queue is closed");
    assert (not !committed)

let test_final_turn_probe_preserves_pending_work () =
  let queue = Steering.create ~accepting:true in
  enqueue queue Steering.Steering "one";
  enqueue queue Steering.Follow_up "later";
  let delivered = ref [] in
  let result =
    Steering.drain queue ~include_follow_up:true ~final_turn:true
      ~append:(fun content ->
          delivered := !delivered @ [content];
          Ok ())
      ()
  in
  assert (result = Ok true);
  assert (!delivered = []);
  assert (Steering.pending_contents queue = [`String "one"; `String "later"]);
  assert (not (Steering.accepting queue))

let test_clear_returns_only_text_and_empties_queues () =
  let queue = Steering.create ~accepting:true in
  let image_content =
    `List
      [`Assoc
         ["type", `String "image"; "mimeType", `String "image/png";
          "data", `String "secret-image-payload"]]
  in
  ok
    (Steering.enqueue queue Steering.Steering
       { Steering.message = "image message"; content = image_content }
       (fun () -> Ok ()));
  enqueue queue Steering.Follow_up "later";
  let steering, follow_up = Steering.clear queue in
  assert (steering = ["image message"]);
  assert (follow_up = ["later"]);
  assert (Steering.pending_contents queue = []);
  let returned =
    Yojson.Basic.to_string
      (`List (List.map (fun text -> `String text) steering))
  in
  assert (not (contains returned "secret-image-payload"))

let test_commit_failure_leaves_queue_unchanged () =
  let queue = Steering.create ~accepting:true in
  match
    Steering.enqueue queue Steering.Steering (message "not queued") (fun () ->
        Error "write failed")
  with
  | Ok () -> failwith "enqueue succeeded despite commit failure"
  | Error error -> assert (error = "write failed");
  assert (Steering.snapshot queue = (0, 0));
  assert (Steering.accepting queue)

let test_commit_exception_leaves_queue_unchanged () =
  let queue = Steering.create ~accepting:true in
  let raised =
    try
      ignore
        (Steering.enqueue queue Steering.Steering (message "not queued") (fun () ->
             failwith "write failed"));
      false
    with exn -> Printexc.to_string exn = "Failure(\"write failed\")"
  in
  assert raised;
  assert (Steering.snapshot queue = (0, 0))

let test_concurrent_enqueue_clear_and_snapshot () =
  let queue = Steering.create ~accepting:true in
  let mutex = Mutex.create () in
  let condition = Condition.create () in
  let ready = ref 0 in
  let thread_count = 6 in
  let synchronized f =
    Mutex.lock mutex;
    incr ready;
    if !ready = thread_count then Condition.broadcast condition
    else Condition.wait condition mutex;
    Mutex.unlock mutex;
    f ()
  in
  let producer_results = Array.make 4 [] in
  let producers =
    List.init 4 (fun producer ->
        Thread.create
          (fun () ->
            synchronized (fun () ->
                let results = ref [] in
                for index = 1 to 8 do
                  Mutex.lock mutex;
                  let result =
                    Steering.enqueue queue Steering.Steering
                      (message (Printf.sprintf "producer-%d-message-%d" producer index))
                      (fun () -> Ok ())
                  in
                  Mutex.unlock mutex;
                  results := result :: !results
                done;
                producer_results.(producer) <- List.rev !results))
          ())
  in
  let clearer =
    Thread.create
      (fun () ->
        synchronized (fun () ->
            for _ = 1 to 5 do
              Mutex.lock mutex;
              ignore (Steering.clear queue);
              Mutex.unlock mutex
            done))
      ()
  in
  let snapshots = ref [] in
  let reader =
    Thread.create
      (fun () ->
        synchronized (fun () ->
            for _ = 1 to 50 do
              Mutex.lock mutex;
              let steering, follow_up = Steering.snapshot queue in
              Mutex.unlock mutex;
              snapshots := (steering, follow_up) :: !snapshots
            done))
      ()
  in
  List.iter Thread.join (producers @ [clearer; reader]);
  Array.iter
    (fun results ->
      assert (List.length results = 8);
      List.iter
        (function
          | Ok () -> ()
          | Error error -> assert (contains error "32"))
        results)
    producer_results;
  assert (List.length !snapshots = 50);
  List.iter
    (fun (steering, follow_up) ->
      assert (steering >= 0 && steering <= Steering.max_pending_queue);
      assert (follow_up >= 0 && follow_up <= Steering.max_pending_queue))
    !snapshots;
  ignore (Steering.clear queue);
  assert (Steering.snapshot queue = (0, 0))

let () =
  test_nonfinal_empty_drain_closes_acceptance ();
  test_final_turn_probe_preserves_pending_work ();
  test_clear_returns_only_text_and_empties_queues ();
  test_commit_failure_leaves_queue_unchanged ();
  test_commit_exception_leaves_queue_unchanged ();
  test_concurrent_enqueue_clear_and_snapshot ();
  print_endline "test_steering_state: ok"
