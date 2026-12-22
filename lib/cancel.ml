let cancellation_message = "generation cancelled"

(* Signal handlers and prompt worker threads can access cancellation state
   concurrently. Atomics keep the signal path free of mutex operations. *)
let requested = Atomic.make false
let next_registration = Atomic.make 0
let active = Atomic.make []

let cancel_requested () = Atomic.get requested

let reset_cancel () = Atomic.set requested false

let clear_active () = Atomic.set active []

let read_proc_line path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> Some (input_line channel))
  with Sys_error _ | End_of_file -> None

let child_pids pid =
  let path = Printf.sprintf "/proc/%d/task/%d/children" pid pid in
  match read_proc_line path with
  | None -> []
  | Some line ->
    String.split_on_char ' ' line
    |> List.filter_map (fun token ->
           let token = String.trim token in
           match int_of_string_opt token with
           | Some child when child > 0 -> Some child
           | _ -> None)

let rec collect_process_tree pid visited acc =
  if List.mem pid visited then acc
  else
    let visited = pid :: visited in
    let acc =
      List.fold_left
        (fun acc child -> collect_process_tree child visited acc)
        acc (child_pids pid)
    in
    pid :: acc

let process_tree_leaf_first pid = List.rev (collect_process_tree pid [] [])

let signal_pid pid signal =
  (* ESRCH means the process is already gone; other signal errors are also
     best-effort here because cancellation has no separate error channel. *)
  try Unix.kill pid signal with Unix.Unix_error _ -> ()

let process_group pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  match read_proc_line path with
  | None -> None
  | Some stat -> (
    match String.rindex_opt stat ')' with
    | None -> None
    | Some close ->
      let rest =
        String.sub stat (close + 1) (String.length stat - close - 1)
        |> String.trim
      in
      let fields = String.split_on_char ' ' rest |> List.filter (fun field -> field <> "") in
      match fields with
      | _state :: _parent :: group :: _ -> int_of_string_opt group
      | _ -> None)

let signal_process_group ~fallback pid signal =
  try
    if fallback || process_group pid = Some pid then Unix.kill (-pid) signal
  with Unix.Unix_error _ -> ()

let process_is_live pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  match read_proc_line path with
  | None -> false
  | Some stat -> (
    match String.rindex_opt stat ')' with
    | None -> true
    | Some close ->
      let rest =
        String.sub stat (close + 1) (String.length stat - close - 1)
        |> String.trim
      in
      if rest = "" then true
      else
        match rest.[0] with
        | 'Z' | 'X' | 'x' -> false
        | _ -> true)

let dedup pids =
  List.fold_left
    (fun acc pid -> if List.mem pid acc then acc else pid :: acc)
    [] pids
  |> List.rev

let collect_trees roots =
  List.map (fun (pid, _) -> process_tree_leaf_first pid) roots

let rec wait_for_processes roots known_pids deadline =
  let current_pids = collect_trees roots |> List.flatten in
  let new_pids =
    List.filter (fun pid -> not (List.mem pid known_pids)) current_pids
  in
  List.iter (fun pid -> signal_pid pid Sys.sigkill) new_pids;
  List.iter
    (fun (pid, fallback) -> signal_process_group ~fallback pid Sys.sigkill)
    roots;
  let pids = dedup (known_pids @ current_pids) in
  let live = List.filter process_is_live pids in
  if live <> [] && Unix.gettimeofday () < deadline then (
    (try ignore (Unix.select [] [] [] 0.01) with Unix.Unix_error _ -> ());
    wait_for_processes roots pids deadline)

let terminate_processes roots =
  if roots <> [] then (
    let initial_trees = collect_trees roots in
    let initial_pids = List.flatten initial_trees in
    List.iter
      (fun tree -> List.iter (fun pid -> signal_pid pid Sys.sigterm) tree)
      initial_trees;
    List.iter
      (fun (pid, fallback) -> signal_process_group ~fallback pid Sys.sigterm)
      roots;
    (try ignore (Unix.select [] [] [] 0.1) with Unix.Unix_error _ -> ());
    let final_trees = collect_trees roots in
    let final_pids = List.flatten final_trees in
    let kill_pids = dedup (initial_pids @ final_pids) in
    List.iter (fun pid -> signal_pid pid Sys.sigkill) kill_pids;
    List.iter
      (fun (pid, fallback) -> signal_process_group ~fallback pid Sys.sigkill)
      roots;
    wait_for_processes roots kill_pids (Unix.gettimeofday () +. 1.0))

let terminate_process_tree ?(group_fallback = false) pid =
  terminate_processes [pid, group_fallback]

let request_cancel () =
  Atomic.set requested true;
  terminate_processes
    (List.map (fun (_, pid, fallback) -> pid, fallback) (Atomic.get active))

let update_active f =
  let rec loop () =
    let current = Atomic.get active in
    let updated = f current in
    if Atomic.compare_and_set active current updated then ()
    else loop ()
  in
  loop ()

let track_pid ?(group_fallback = false) pid =
  if pid <= 0 then invalid_arg "Cancel.track_pid";
  let registration = Atomic.fetch_and_add next_registration 1 in
  update_active (fun current -> (registration, pid, group_fallback) :: current);
  (* If cancellation won the race with registration, terminate this child too.
     Otherwise the cancellation snapshot already contains it. *)
  if cancel_requested () then terminate_process_tree pid;
  let released = ref false in
  fun () ->
    if not !released then (
      released := true;
      update_active
        (List.filter (fun (id, _, _) -> id <> registration)))
