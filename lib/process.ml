(* Run a command without a shell.

   Stdout, stderr, and stdin are redirected to files when requested and
   inherited otherwise. The return value is the raw wait status, the
   same encoding Sys.command returns, so callers can report
   "failed with status %d" unchanged. Callers that need a timeout pass
   GNU timeout as the first argv entries; this module does not impose
   its own kill policy. *)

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

let run ?stdin ?stdout ?stderr argv =
  if argv = [] then Error "no command supplied"
  else
    try
      let pid = Unix.fork () in
      if pid = 0 then (
        let attempt : unit -> unit =
          fun () ->
            try
              (match stdin with
               | Some path -> redirect_to_file Unix.stdin path 0o644
               | None -> ());
              (match stdout with
               | Some path -> redirect_to_file Unix.stdout path 0o600
               | None -> ());
              (match stderr with
               | Some path -> redirect_to_file Unix.stderr path 0o600
               | None -> ());
              Unix.execvp (List.hd argv) (Array.of_list argv)
            with exn ->
              (try write_all Unix.stderr (Printexc.to_string exn ^ "\n")
               with _ -> ());
              Unix._exit 127
        in
        attempt ();
        exit 127)
      else
        let rec wait () =
          try Unix.waitpid [] pid
          with Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
        in
        let _, status = wait () in
        let status =
          match status with
          | Unix.WEXITED code -> code
          (* Sys.command uses 255 for signal termination on this runtime. *)
          | Unix.WSIGNALED _ -> 255
          | Unix.WSTOPPED signal -> signal
        in
        Ok status
    with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
