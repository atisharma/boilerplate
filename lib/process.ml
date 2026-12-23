(* Run a command without a shell.

   Stdout, stderr, and stdin are redirected to files when requested and
   inherited otherwise. The return value is the child exit code, or 255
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

let environment_with overrides =
  let names = List.map fst overrides in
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

let run ?stdin ?stdout ?stderr ?on_stdout ?env argv =
  if Cancel.cancel_requested () then Error Cancel.cancellation_message
  else if argv = [] then Error "no command supplied"
  else if stdout <> None && on_stdout <> None then
    Error "stdout file and on_stdout cannot be combined"
  else
    let child_environment = Option.map environment_with env in
    let argv =
      match env, argv with
      | Some overrides, executable :: rest -> (
        match List.assoc_opt "PATH" overrides with
        | Some path -> resolve_executable path executable :: rest
        | None -> argv)
      | _ -> argv
    in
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
              (match stdin with
               | Some path -> redirect_to_file Unix.stdin path 0o644
               | None -> ());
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
              (match child_environment with
               | Some environment ->
                 Unix.execvpe (List.hd argv) (Array.of_list argv) environment
               | None -> Unix.execvp (List.hd argv) (Array.of_list argv))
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
