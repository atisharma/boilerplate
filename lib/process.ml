(* Run a command without a shell.

   Stdout and stderr are redirected to files when requested and inherited
   otherwise. Stdin defaults to /dev/null; callers provide it explicitly when
   needed. The return value is the child exit code, or 255
   when it is signaled, matching Sys.command. Callers that need a timeout
   pass GNU timeout as the first argv entries; this module does not impose
   its own kill policy. Descriptors are not forced close-on-exec, so
   descendants can keep inherited streams open. *)

let redirect_to_file fd path mode =
  let flags =
    if fd = Unix.stdin then [Unix.O_RDONLY]
    else [Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC]
  in
  let file_fd = Unix.openfile path flags mode in
  Unix.dup2 file_fd fd;
  if file_fd <> fd then Unix.close file_fd

let write_all fd data =
  let buffer = Bytes.of_string data in
  let offset = ref 0 in
  while !offset < Bytes.length buffer do
    let written = Unix.write fd buffer !offset (Bytes.length buffer - !offset) in
    offset := !offset + written
  done

let rec wait_for_pid pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> wait_for_pid pid

let status_code status =
  match status with
  | Unix.WEXITED code -> code
  (* Sys.command uses 255 for signal termination on this runtime. *)
  | Unix.WSIGNALED _ -> 255
  (* [status_code] is called only with [wait_for_pid]'s [Unix.waitpid []]
     result; stopped and continued statuses are never requested. *)
  | _ -> assert false

let close_noerr fd = try Unix.close fd with _ -> ()

type child = {
  pid : int;
  mutable stdout_fd : Unix.file_descr option;
  mutable stderr_fd : Unix.file_descr option;
}

let child_pid child = child.pid
let stdout_fd child = child.stdout_fd
let stderr_fd child = child.stderr_fd

let close_stdout child =
  match child.stdout_fd with
  | None -> ()
  | Some fd ->
    close_noerr fd;
    child.stdout_fd <- None

let close_stderr child =
  match child.stderr_fd with
  | None -> ()
  | Some fd ->
    close_noerr fd;
    child.stderr_fd <- None

let environment_with ?(exclude_env = []) overrides =
  let names = List.map fst overrides @ exclude_env in
  let inherited =
    Array.to_list (Unix.environment ())
    |> List.filter (fun entry ->
           not
             (List.exists
                (fun name -> String.starts_with ~prefix:(name ^ "=") entry)
                names))
  in
  Array.of_list
    (inherited @ List.map (fun (name, value) -> name ^ "=" ^ value) overrides)

let resolve_executable path executable =
  if executable = "" || String.contains executable '/' then executable
  else
    let rec search = function
      | [] -> executable
      | directory :: rest ->
        let candidate =
          Filename.concat (if directory = "" then "." else directory) executable
        in
        (try
           Unix.access candidate [Unix.X_OK];
           candidate
         with Unix.Unix_error _ -> search rest)
    in
    search (String.split_on_char ':' path)

let prepare_command ?exclude_env env argv =
  let child_environment =
    if env = None && exclude_env = None then None
    else
      Some
        (environment_with ?exclude_env (Option.value ~default:[] env))
  in
  let argv =
    match env, argv with
    | Some overrides, executable :: rest -> (
      match List.assoc_opt "PATH" overrides with
      | Some path -> resolve_executable path executable :: rest
      | None -> argv)
    | _ -> argv
  in
  child_environment, argv

let exec_command child_environment argv =
  match child_environment with
  | Some environment ->
    Unix.execvpe (List.hd argv) (Array.of_list argv) environment
  | None -> Unix.execvp (List.hd argv) (Array.of_list argv)

let run ?stdin ?stdout ?stderr ?on_stdout ?env ?exclude_env argv =
  if Cancel.cancel_requested () then Error Cancel.cancellation_message
  else if argv = [] then Error "no command supplied"
  else if stdout <> None && on_stdout <> None then
    Error "stdout file and on_stdout cannot be combined"
  else
    let stdin = Option.value ~default:"/dev/null" stdin in
    let child_environment, argv = prepare_command ?exclude_env env argv in
    try
      let pipe =
        match on_stdout with
        | Some _ -> Some (Unix.pipe ())
        | None -> None
      in
      let pid =
        try Unix.fork ()
        with exn ->
          (match pipe with
           | Some (read_fd, write_fd) -> close_noerr read_fd; close_noerr write_fd
           | None -> ());
          raise exn
      in
      if pid = 0 then (
        Cancel.clear_active ();
        if Cancel.cancel_requested () then Unix._exit 130;
        let attempt : unit -> unit =
          fun () ->
            try
              redirect_to_file Unix.stdin stdin 0o644;
              (match pipe with
               | Some (read_fd, write_fd) ->
                 Unix.close read_fd;
                 Unix.dup2 write_fd Unix.stdout;
                 if write_fd <> Unix.stdout then Unix.close write_fd
               | None ->
                 (match stdout with
                  | Some path -> redirect_to_file Unix.stdout path 0o600
                  | None -> ())
              );
              (match stderr with
               | Some path -> redirect_to_file Unix.stderr path 0o600
               | None -> ());
              exec_command child_environment argv
            with exn ->
              (try write_all Unix.stderr (Printexc.to_string exn ^ "\n")
               with _ -> ());
              Unix._exit 127
        in
        attempt ();
        exit 127)
      else
        let release = Cancel.track_pid pid in
        if Cancel.cancel_requested () then Cancel.terminate_process_tree pid;
        Fun.protect
          ~finally:release
          (fun () ->
            match pipe with
            | Some (read_fd, write_fd) ->
              close_noerr write_fd;
              let read_result =
                try
                  let buffer = Bytes.create 4096 in
                  let rec read_some () =
                    try Unix.read read_fd buffer 0 (Bytes.length buffer)
                    with Unix.Unix_error (Unix.EINTR, _, _) -> read_some ()
                  in
                  let rec loop () =
                    let count = read_some () in
                    if count > 0 then (
                      (match on_stdout with
                       | Some callback -> callback (Bytes.sub_string buffer 0 count)
                       | None -> ());
                      loop ())
                  in
                  loop ();
                  Ok ()
                with exn -> Error (Printexc.to_string exn)
              in
              close_noerr read_fd;
              let _, status = wait_for_pid pid in
              if Cancel.cancel_requested () then Error Cancel.cancellation_message
              else
                (match read_result with
                 | Error error -> Error error
                 | Ok () -> Ok (status_code status))
            | None ->
              let _, status = wait_for_pid pid in
              if Cancel.cancel_requested () then Error Cancel.cancellation_message
              else Ok (status_code status))
    with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

let rec waitpid_nonblocking pid =
  try Unix.waitpid [Unix.WNOHANG] pid with
  | Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_nonblocking pid

let wait_nonblocking child =
  try
    let waited, status = waitpid_nonblocking child.pid in
    if waited = 0 then Ok None else Ok (Some (status_code status))
  with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

let wait child =
  try
    let _, status = wait_for_pid child.pid in
    Ok (status_code status)
  with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

(* Start a detached child with EOF-capable stdin and bounded-capture pipes.
   The caller owns reaping and explicit termination. In particular, this child
   is not registered with prompt-wide cancellation. *)
let start_captured ?stdin ?env ?exclude_env argv =
  if argv = [] then Error "no command supplied"
  else
    let stdin = Option.value ~default:"/dev/null" stdin in
    let child_environment, argv = prepare_command ?exclude_env env argv in
    try
      let stdout_read, stdout_write = Unix.pipe () in
      let stderr_read, stderr_write =
        try Unix.pipe () with exn ->
          close_noerr stdout_read;
          close_noerr stdout_write;
          raise exn
      in
      (try
         List.iter Unix.set_close_on_exec
           [stdout_read; stdout_write; stderr_read; stderr_write]
       with exn ->
         List.iter close_noerr
           [stdout_read; stdout_write; stderr_read; stderr_write];
         raise exn);
      let pid =
        try Unix.fork () with exn ->
          List.iter close_noerr
            [stdout_read; stdout_write; stderr_read; stderr_write];
          raise exn
      in
      if pid = 0 then (
        Cancel.clear_active ();
        (try ignore (Unix.setsid ()) with _ -> ());
        (try Sys.set_signal Sys.sigint Sys.Signal_default with _ -> ());
        let attempt : unit -> unit =
          fun () ->
            try
              redirect_to_file Unix.stdin stdin 0o644;
              Unix.close stdout_read;
              Unix.close stderr_read;
              Unix.dup2 stdout_write Unix.stdout;
              if stdout_write <> Unix.stdout then Unix.close stdout_write;
              Unix.dup2 stderr_write Unix.stderr;
              if stderr_write <> Unix.stderr then Unix.close stderr_write;
              exec_command child_environment argv
            with exn ->
              (try write_all Unix.stderr (Printexc.to_string exn ^ "\n")
               with _ -> ());
              Unix._exit 127
        in
        attempt ();
        Unix._exit 127)
      else (
        close_noerr stdout_write;
        close_noerr stderr_write;
        match
          (try
             Unix.set_nonblock stdout_read;
             Unix.set_nonblock stderr_read;
             Ok ()
           with Unix.Unix_error (error, _, _) ->
             Error (Unix.error_message error))
        with
        | Ok () ->
          Ok { pid; stdout_fd = Some stdout_read; stderr_fd = Some stderr_read }
        | Error error ->
          close_noerr stdout_read;
          close_noerr stderr_read;
          Cancel.terminate_process_tree ~group_fallback:true pid;
          (try ignore (wait_for_pid pid) with _ -> ());
          Error error)
    with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
