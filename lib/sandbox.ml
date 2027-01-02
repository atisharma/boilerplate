type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
  truncated : bool;
}

type visible_mount = {
  path : string;
  access : string;
  kind : string;
}

type capability = {
  execute :
    session_dir:string -> id:string -> argv:string list -> (output, string) result;
  execute_with_timeout :
    session_dir:string -> id:string -> timeout_seconds:int -> argv:string list ->
    (output, string) result;
}

let max_output_bytes = 1_048_576
let wrapper_env_exclusions = ["BOILERPLATE_SANDBOX_SECRETS_MOUNTS"]
let output_truncated_marker = "\n[output truncated]"

type bounded_accumulator = {
  buffer : Buffer.t;
  mutable overflow : bool;
  mutable retained_bytes : int;
}

let make_bounded_accumulator () =
  { buffer = Buffer.create 4096; overflow = false; retained_bytes = 0 }

let add_bounded accumulator chunk =
  if not accumulator.overflow then (
    let available = max_output_bytes - Buffer.length accumulator.buffer in
    let count = min available (String.length chunk) in
    if count > 0 then (
      Buffer.add_substring accumulator.buffer chunk 0 count;
      accumulator.retained_bytes <- accumulator.retained_bytes + count);
    if count < String.length chunk then accumulator.overflow <- true)

let rec safe_cut text index =
  if index <= 0 then 0
  else
    let code = Char.code text.[index] in
    if code land 0xc0 = 0x80 then safe_cut text (index - 1) else index

let truncate_prefix text =
  let prefix_length = max_output_bytes - String.length output_truncated_marker in
  String.sub text 0 (safe_cut text prefix_length) ^ output_truncated_marker

let finish_bounded accumulator =
  let text = Buffer.contents accumulator.buffer in
  if accumulator.overflow then truncate_prefix text, true else text, false

let read_bounded_file path =
  let accumulator = make_bounded_accumulator () in
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let buffer = Bytes.create 4096 in
        let rec loop () =
          if not accumulator.overflow then (
            let count = input channel buffer 0 (Bytes.length buffer) in
            if count > 0 then (
              add_bounded accumulator (Bytes.sub_string buffer 0 count);
              loop ()))
        in
        loop ();
        Ok (finish_bounded accumulator))
  with Sys_error message -> Error message

let ( let* ) = Result.bind

let remove path = try Sys.remove path with Sys_error _ -> ()

let canonical_directory path =
  try
    let resolved = Unix.realpath path in
    if not (Sys.is_directory resolved) then Error "path is not a directory"
    else Ok resolved
  with Unix.Unix_error (error, operation, argument) ->
    Error (Printf.sprintf "%s: %s %s: %s" path operation argument (Unix.error_message error))

let canonical_workspace session_dir id =
  let* session_dir = canonical_directory session_dir in
  let path = Filename.concat session_dir (id ^ ".workspace") in
  let* workspace = canonical_directory path in
  if Filename.dirname workspace <> session_dir
     || Filename.basename workspace <> id ^ ".workspace" then
    Error "workspace escapes the session directory"
  else Ok (session_dir, workspace)

let validate_sandbox sandbox = Util.validate_executable ~label:sandbox sandbox

let starts_with prefix value =
  String.length prefix <= String.length value
  && String.sub value 0 (String.length prefix) = prefix

let expand_mount_path path =
  if path = "~" then
    match Sys.getenv_opt "HOME" with
    | Some home when home <> "" -> Ok home
    | _ -> Error "mount path ~ requires HOME"
  else if starts_with "~/" path then
    match Sys.getenv_opt "HOME" with
    | Some home when home <> "" -> Ok (home ^ String.sub path 1 (String.length path - 1))
    | _ -> Error "mount path ~ requires HOME"
  else Ok path

let parse_mount_list name =
  match Sys.getenv_opt name with
  | None | Some "" -> Ok []
  | Some value -> (
    let parsed =
      try Ok (Yojson.Basic.from_string value) with
      | Yojson.Json_error _ -> Error (name ^ " must be a JSON array of paths")
    in
    match parsed with
    | Error error -> Error error
    | Ok (`List values) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | `String path :: rest ->
          let* path = expand_mount_path path in
          if path = "" || String.contains path '\000' || String.contains path '\n' then
            Error (name ^ " contains an invalid mount path")
          else if Filename.is_relative path then
            Error (name ^ " mount paths must be absolute or start with ~/")
          else
            let* canonical =
              try Ok (Unix.realpath path)
              with Unix.Unix_error (error, _, _) ->
                Error
                  (Printf.sprintf "%s mount path %s: %s" name path
                     (Unix.error_message error))
            in
            let* () =
              try
                let kind = (Unix.stat canonical).Unix.st_kind in
                if kind = Unix.S_DIR || kind = Unix.S_REG then Ok ()
                else Error (name ^ " mount path must be a regular file or directory")
              with Unix.Unix_error (error, _, _) ->
                Error
                  (Printf.sprintf "%s mount path %s: %s" name canonical
                     (Unix.error_message error))
            in
            loop (canonical :: acc) rest
        | _ -> Error (name ^ " must be a JSON array of path strings")
      in
      loop [] values
    | Ok _ -> Error (name ^ " must be a JSON array of path strings"))

let entry_exists path =
  try
    ignore (Unix.lstat path);
    true
  with
  | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> false

let canonical_results_directory ~session_dir ~id =
  let directory_name = id ^ ".results" in
  let path = Filename.concat session_dir directory_name in
  if not (entry_exists path) then Ok None
  else
    let* resolved = canonical_directory path in
    if Filename.dirname resolved <> session_dir
       || Filename.basename resolved <> directory_name then
      Error "results directory must be a direct *.results child of the session directory"
    else Ok (Some resolved)

let parse_path_prepend mounts =
  match Sys.getenv_opt "BOILERPLATE_SANDBOX_PATH_PREPEND" with
  | None | Some "" -> Ok []
  | Some value -> (
    let parsed =
      try Ok (Yojson.Basic.from_string value) with
      | Yojson.Json_error _ ->
        Error "BOILERPLATE_SANDBOX_PATH_PREPEND must be a JSON array of paths"
    in
    match parsed with
    | Error error -> Error error
    | Ok (`List values) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | `String path :: rest ->
          let* path = expand_mount_path path in
          if path = "" || String.contains path '\000' || String.contains path '\n' then
            Error "BOILERPLATE_SANDBOX_PATH_PREPEND contains an invalid path"
          else if Filename.is_relative path then
            Error "BOILERPLATE_SANDBOX_PATH_PREPEND paths must be absolute or start with ~/"
          else
            let* canonical =
              try Ok (Unix.realpath path)
              with Unix.Unix_error (error, _, _) ->
                Error
                  (Printf.sprintf "path_prepend %s: %s" path
                     (Unix.error_message error))
            in
            let* () =
              if not (List.mem canonical mounts) then
                Error ("path_prepend path is not a configured mount: " ^ canonical)
              else if not (Sys.is_directory canonical) then
                Error ("path_prepend path must be a directory: " ^ canonical)
              else Ok ()
            in
            loop (canonical :: acc) rest
        | _ -> Error "BOILERPLATE_SANDBOX_PATH_PREPEND must be a JSON array of path strings"
      in
      loop [] values
    | Ok _ -> Error "BOILERPLATE_SANDBOX_PATH_PREPEND must be a JSON array of path strings")

let visible_mounts ?session_dir () =
  ignore session_dir;
  let* () = Result.map (fun _ -> ()) (Project.of_env ()) in
  let* () =
    match Docs.resolve () with
    | Error error -> Error error
    | Ok _ -> Ok ()
  in
  let* read_only = parse_mount_list "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" in
  let* read_write = parse_mount_list "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" in
  let* secrets = parse_mount_list "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" in
  let* _path_prepend =
    parse_path_prepend (read_only @ read_write @ secrets)
  in
  let configured path = { path; access = "read-only"; kind = "configured" } in
  let writable path = { path; access = "read-write"; kind = "configured" } in
  let secret path = { path; access = "read-only"; kind = "secrets" } in
  Ok (List.map configured read_only @ List.map writable read_write
      @ List.map secret secrets)

type prepared_command = {
  command_args : string list;
  sandbox_env : (string * string) list;
}

let prepare_sandbox ~session_dir ~id ~argv =
  if argv = [] then Error "no command supplied"
  else
    let* project = Project.of_env () in
    let* session_dir, workspace =
      match project with
      | Some _ -> (
        let* session_dir = canonical_directory session_dir in
        Ok (session_dir, Filename.concat session_dir (id ^ ".workspace")))
      | None -> canonical_workspace session_dir id
    in
    let* results_dir = canonical_results_directory ~session_dir ~id in
    let* network = Network_policy.of_env () in
    let* docs_dir =
      match Docs.resolve () with
      | Error error -> Error error
      | Ok None -> Ok None
      | Ok (Some root) ->
        let host_root =
          match project with
          | Some attachment -> attachment.Project.directory
          | None -> workspace
        in
        let mounted_path = Filename.concat host_root Docs.mount_name in
        if entry_exists mounted_path then
          Error
            (Printf.sprintf
               "documentation mount %s collides with workspace path %s"
               Docs.mount_name mounted_path)
        else Ok (Some root)
    in
    let* read_only_mounts = parse_mount_list "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" in
    let* read_write_mounts = parse_mount_list "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" in
    let* secrets_mounts = parse_mount_list "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" in
    let* path_prepend =
      parse_path_prepend (read_only_mounts @ read_write_mounts @ secrets_mounts)
    in
    let* sandbox =
      match Sys.getenv_opt "BOILERPLATE_SANDBOX" with
      | Some sandbox -> validate_sandbox sandbox
      | None -> Error "BOILERPLATE_SANDBOX is not set"
    in
    let env_file_override =
      match Sys.getenv_opt "BOILERPLATE_SANDBOX_ENV_FILE" with
      | Some path when path <> "" ->
        [ ("BOILERPLATE_SANDBOX_ENV_FILE", path) ]
      | _ -> []
    in
    let sandbox_env =
      [ ("BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS",
         String.concat "\n" (read_only_mounts @ secrets_mounts));
        ("BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS",
         String.concat "\n" read_write_mounts);
        ("BOILERPLATE_SANDBOX_NETWORK", Network_policy.to_string network);
        ("BOILERPLATE_SANDBOX_PATH_PREPEND", String.concat "\n" path_prepend);
        ("BOILERPLATE_RESULTS_DIR",
         match results_dir with Some path -> path | None -> "");
        ("BOILERPLATE_SESSION_ID", id) ]
      @ env_file_override @
      match docs_dir with
      | Some root -> [ ("BOILERPLATE_DOCS_DIR", root) ]
      | None -> []
    in
    Ok
      { command_args = [sandbox; session_dir; workspace] @ argv;
        sandbox_env }

let run ~timeout_seconds ~session_dir ~id ~argv =
  if argv = [] then Error "no command supplied"
  else
    let* timeout =
      match timeout_seconds with
      | Some seconds when seconds > 0 -> Ok seconds
      | Some _ -> Error "timeout_seconds must be a positive integer"
      | None -> Util.timeout_seconds ~env:"BOILERPLATE_TOOL_TIMEOUT" ~default:30
    in
    let* prepared = prepare_sandbox ~session_dir ~id ~argv in
    let* timeout_command =
      Util.validate_executable ~label:"/usr/bin/timeout" "/usr/bin/timeout"
    in
    let* stderr_path = Util.temp_file "boilerplate-stderr" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove stderr_path)
      (fun () ->
        let command_args =
          [timeout_command; "--kill-after=5"; string_of_int timeout]
          @ prepared.command_args
        in
        let stdout_accumulator = make_bounded_accumulator () in
        let* status =
          Process.run ~env:prepared.sandbox_env
            ~exclude_env:wrapper_env_exclusions
            ~on_stdout:(add_bounded stdout_accumulator)
            ~stderr:stderr_path command_args
        in
        let stdout, stdout_truncated = finish_bounded stdout_accumulator in
        let* stderr, stderr_truncated = read_bounded_file stderr_path in
        Ok
          { stdout; stderr; exit_code = status;
            truncated = stdout_truncated || stderr_truncated })

type persistent_status = Running | Exited | Timed_out | Stopped

type persistent_snapshot = {
  process_id : string;
  process_status : persistent_status;
  process_exit_code : int option;
  process_stdout : string;
  process_stderr : string;
  process_truncated : bool;
  stdout_bytes : int;
  stderr_bytes : int;
  process_timeout_seconds : int option;
}

type persistent_key = {
  session_dir : string;
  owner : string;
}

type persistent_entry = {
  key : persistent_key;
  process_id : string;
  child : Process.child;
  deadline : float option;
  timeout_seconds : int option;
  stdout_capture : bounded_accumulator;
  stderr_capture : bounded_accumulator;
  mutable process_status : persistent_status;
  mutable process_exit_code : int option;
}

let max_persistent_entries = 8
let persistent_read_chunk_cap = 64
let persistent_entries = ref []
let persistent_lock = ref (Mutex.create ())
let persistent_owner_pid = ref (Unix.getpid ())
let persistent_watcher = ref None
let persistent_watcher_stop = ref false
let persistent_closing = ref false

let ensure_persistent_process () =
  let pid = Unix.getpid () in
  if pid <> !persistent_owner_pid then (
    persistent_lock := Mutex.create ();
    persistent_entries := [];
    persistent_watcher := None;
    persistent_watcher_stop := false;
    persistent_closing := false;
    persistent_owner_pid := pid)

let with_persistent_registry f =
  ensure_persistent_process ();
  let lock = !persistent_lock in
  Mutex.protect lock f

let persistent_status_name = function
  | Running -> "running"
  | Exited -> "exited"
  | Timed_out -> "timed_out"
  | Stopped -> "stopped"

let same_persistent_key left right =
  left.session_dir = right.session_dir && left.owner = right.owner

let find_persistent_locked key process_id =
  List.find_opt
    (fun entry ->
       same_persistent_key entry.key key && entry.process_id = process_id)
    !persistent_entries

let close_persistent_output entry =
  Process.close_stdout entry.child;
  Process.close_stderr entry.child

let read_persistent_fd entry ~stderr fd =
  let buffer = Bytes.create 4096 in
  let accumulator = if stderr then entry.stderr_capture else entry.stdout_capture in
  let close () =
    if stderr then Process.close_stderr entry.child
    else Process.close_stdout entry.child
  in
  let rec loop remaining =
    if remaining > 0 then
      try
        let count = Unix.read fd buffer 0 (Bytes.length buffer) in
        if count = 0 then close ()
        else (
          add_bounded accumulator (Bytes.sub_string buffer 0 count);
          loop (remaining - 1))
      with
      | Unix.Unix_error (Unix.EINTR, _, _) -> loop (remaining - 1)
      | Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
      | Unix.Unix_error _ -> close ()
  in
  loop persistent_read_chunk_cap

let drain_persistent_output entry =
  (match Process.stdout_fd entry.child with
   | Some fd -> read_persistent_fd entry ~stderr:false fd
   | None -> ());
  match Process.stderr_fd entry.child with
  | Some fd -> read_persistent_fd entry ~stderr:true fd
  | None -> ()

let finish_persistent_locked entry status exit_code =
  drain_persistent_output entry;
  close_persistent_output entry;
  entry.process_status <- status;
  entry.process_exit_code <- exit_code

let terminate_persistent_locked entry status =
  Cancel.terminate_process_tree ~group_fallback:true (Process.child_pid entry.child);
  let exit_code =
    match Process.wait entry.child with
    | Ok code -> Some code
    | Error _ -> None
  in
  finish_persistent_locked entry status exit_code

type persistent_process_state =
  | Persistent_running
  | Persistent_exited
  | Persistent_unknown

(* A zombie still owns its PID until waitpid reaps it. Observing that state
   lets us signal the process group before the PID can be reused. *)
let persistent_process_state pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () ->
        match input_line channel with
        | line -> (
          match String.rindex_opt line ')' with
          | None -> Persistent_unknown
          | Some close ->
            let rest =
              String.sub line (close + 1) (String.length line - close - 1)
              |> String.trim
            in
            if rest = "" then Persistent_unknown
            else
              match rest.[0] with
              | 'Z' | 'X' | 'x' -> Persistent_exited
              | _ -> Persistent_running)
        | exception End_of_file -> Persistent_unknown)
  with Sys_error _ | Unix.Unix_error _ -> Persistent_unknown

let enforce_persistent_deadline_locked entry =
  match entry.deadline with
  | Some deadline when Unix.gettimeofday () >= deadline ->
    terminate_persistent_locked entry Timed_out
  | Some _ | None -> ()

let poll_persistent_entry_locked entry =
  if entry.process_status <> Running then ()
  else
    match persistent_process_state (Process.child_pid entry.child) with
    | Persistent_exited -> terminate_persistent_locked entry Exited
    | Persistent_running -> enforce_persistent_deadline_locked entry
    | Persistent_unknown -> (
      (* Without procfs there is no safe way to inspect a child before
         waitpid reaps it. Do not signal a possibly reused PID afterwards. *)
      match Process.wait_nonblocking entry.child with
      | Ok (Some exit_code) ->
        finish_persistent_locked entry Exited (Some exit_code)
      | Ok None -> enforce_persistent_deadline_locked entry
      | Error _ -> finish_persistent_locked entry Exited None)

let persistent_snapshot_locked entry =
  let stdout, stdout_truncated = finish_bounded entry.stdout_capture in
  let stderr, stderr_truncated = finish_bounded entry.stderr_capture in
  { process_id = entry.process_id;
    process_status = entry.process_status;
    process_exit_code = entry.process_exit_code;
    process_stdout = stdout;
    process_stderr = stderr;
    process_truncated = stdout_truncated || stderr_truncated;
    stdout_bytes = entry.stdout_capture.retained_bytes;
    stderr_bytes = entry.stderr_capture.retained_bytes;
    process_timeout_seconds = entry.timeout_seconds }

let persistent_snapshot_for_read_locked entry =
  if entry.process_status = Running then drain_persistent_output entry;
  persistent_snapshot_locked entry

let remove_persistent_entry_locked entry =
  close_persistent_output entry;
  persistent_entries :=
    List.filter (fun candidate -> candidate != entry) !persistent_entries

let rec check_persistent_capacity_locked ?(evict = true) key =
  let current =
    List.filter (fun entry -> same_persistent_key entry.key key) !persistent_entries
  in
  if List.length current < max_persistent_entries then Ok ()
  else
    (* Entries are prepended on start, so the oldest terminal entry is the
       first terminal entry in reverse start order. *)
    match
      List.find_opt
        (fun entry -> entry.process_status <> Running)
        (List.rev current)
    with
    | None ->
      Error
        (Printf.sprintf
           "persistent process registry is full (%d entries for this session)"
           max_persistent_entries)
    | Some _ when not evict -> Ok ()
    | Some oldest ->
      remove_persistent_entry_locked oldest;
      check_persistent_capacity_locked key

let rec persistent_watch_loop () =
  if not !persistent_watcher_stop then
    try
      with_persistent_registry (fun () ->
          List.iter poll_persistent_entry_locked !persistent_entries;
          let descriptors =
            !persistent_entries
            |> List.concat_map (fun entry ->
                 match Process.stdout_fd entry.child, Process.stderr_fd entry.child with
                 | Some stdout, Some stderr -> [stdout; stderr]
                 | Some stdout, None -> [stdout]
                 | None, Some stderr -> [stderr]
                 | None, None -> [])
          in
          if descriptors <> [] then
            try
              let ready, _, _ = Unix.select descriptors [] [] 0.05 in
              List.iter
                (fun entry ->
                   (match Process.stdout_fd entry.child with
                    | Some fd when List.memq fd ready ->
                      read_persistent_fd entry ~stderr:false fd
                    | _ -> ());
                   match Process.stderr_fd entry.child with
                   | Some fd when List.memq fd ready ->
                     read_persistent_fd entry ~stderr:true fd
                   | _ -> ())
                !persistent_entries
            with Unix.Unix_error _ -> ());
      Thread.delay 0.05;
      persistent_watch_loop ()
    with _ ->
      if not !persistent_watcher_stop then (
        (try Thread.delay 0.05 with _ -> ());
        persistent_watch_loop ())

let ensure_persistent_watcher_locked () =
  if !persistent_closing then Error "persistent process registry is shutting down"
  else if !persistent_watcher <> None then Ok ()
  else
    try
      let thread = Thread.create persistent_watch_loop () in
      persistent_watcher := Some thread;
      Ok ()
    with exn -> Error (Printexc.to_string exn)

let start_persistent ~session_dir ~id ~process_id ~timeout_seconds ~argv =
  if process_id = "" then Error "persistent process id must be non-empty"
  else
    let* timeout_seconds =
      match timeout_seconds with
      | Some seconds when seconds > 0 -> Ok (Some seconds)
      | Some _ -> Error "timeout_seconds must be a positive integer"
      | None -> Ok None
    in
    let* canonical_session_dir = canonical_directory session_dir in
    let* prepared =
      prepare_sandbox ~session_dir:canonical_session_dir ~id ~argv
    in
    let key = { session_dir = canonical_session_dir; owner = id } in
    with_persistent_registry (fun () ->
        List.iter poll_persistent_entry_locked !persistent_entries;
        if !persistent_closing then Error "persistent process registry is shutting down"
        else if find_persistent_locked key process_id <> None then
          Error ("duplicate persistent process id: " ^ process_id)
        else
          match check_persistent_capacity_locked ~evict:false key with
          | Error error -> Error error
          | Ok () -> (
            match
              Process.start_captured ~stdin:"/dev/null"
                ~env:prepared.sandbox_env ~exclude_env:wrapper_env_exclusions
                prepared.command_args
            with
            | Error error -> Error error
            | Ok child ->
              let started_at = Unix.gettimeofday () in
              let entry =
                { key; process_id; child;
                  deadline =
                    (match timeout_seconds with
                     | Some seconds -> Some (started_at +. float_of_int seconds)
                     | None -> None);
                  timeout_seconds;
                  stdout_capture = make_bounded_accumulator ();
                  stderr_capture = make_bounded_accumulator ();
                  process_status = Running; process_exit_code = None }
              in
              (match ensure_persistent_watcher_locked () with
               | Error error ->
                 terminate_persistent_locked entry Stopped;
                 Error error
               | Ok () ->
                 (match check_persistent_capacity_locked key with
                  | Error error ->
                    terminate_persistent_locked entry Stopped;
                    Error error
                  | Ok () ->
                    persistent_entries := entry :: !persistent_entries;
                    poll_persistent_entry_locked entry;
                    Ok (persistent_snapshot_locked entry)))))

let with_persistent_entry ~session_dir ~id ~process_id f =
  let* canonical_session_dir = canonical_directory session_dir in
  let key = { session_dir = canonical_session_dir; owner = id } in
  with_persistent_registry (fun () ->
      List.iter poll_persistent_entry_locked !persistent_entries;
      match find_persistent_locked key process_id with
      | None -> Error ("unknown persistent process: " ^ process_id)
      | Some entry -> f entry)

let persistent_status ~session_dir ~id ~process_id =
  with_persistent_entry ~session_dir ~id ~process_id (fun entry ->
      Ok (persistent_snapshot_for_read_locked entry))

let persistent_output ~session_dir ~id ~process_id =
  with_persistent_entry ~session_dir ~id ~process_id (fun entry ->
      Ok (persistent_snapshot_for_read_locked entry))

let stop_persistent ~session_dir ~id ~process_id =
  with_persistent_entry ~session_dir ~id ~process_id (fun entry ->
      if entry.process_status <> Running then
        Ok (persistent_snapshot_locked entry, true)
      else (
        terminate_persistent_locked entry Stopped;
        Ok (persistent_snapshot_locked entry, false)))

let cleanup_persistent_on_exit () =
  if Unix.getpid () = !persistent_owner_pid then
    with_persistent_registry (fun () ->
        persistent_closing := true;
        persistent_watcher_stop := true;
        List.iter
          (fun entry ->
             if entry.process_status = Running then terminate_persistent_locked entry Stopped
             else close_persistent_output entry)
          !persistent_entries;
        persistent_entries := [])

let () = at_exit cleanup_persistent_on_exit

let execute ~session_dir ~id ~argv =
  run ~timeout_seconds:None ~session_dir ~id ~argv

let execute_with_timeout ~session_dir ~id ~timeout_seconds ~argv =
  run ~timeout_seconds:(Some timeout_seconds) ~session_dir ~id ~argv

let default_capability : capability = { execute; execute_with_timeout }
