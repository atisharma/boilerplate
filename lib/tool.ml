type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
}

let ( let* ) = Result.bind

let read_text path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> Ok (really_input_string channel (in_channel_length channel)))
  with Sys_error message -> Error message | End_of_file -> Error "unexpected end of file"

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

let validate_executable path =
  if Filename.is_relative path || not (Sys.file_exists path) then
    Error (path ^ " must be an absolute existing executable")
  else
    let* resolved =
      try Ok (Unix.realpath path) with Unix.Unix_error (error, _, _) ->
        Error ("cannot resolve executable: " ^ Unix.error_message error)
    in
    if (Unix.lstat resolved).Unix.st_kind <> Unix.S_REG then
      Error (path ^ " must resolve to a regular executable file")
    else
      try
        Unix.access resolved [Unix.X_OK];
        Ok path
      with Unix.Unix_error (error, _, _) ->
        Error ("executable is not runnable: " ^ Unix.error_message error)

let validate_sandbox sandbox = validate_executable sandbox

let temp_file prefix suffix =
  try Ok (Filename.temp_file prefix suffix) with Sys_error message -> Error message

let timeout_seconds () =
  match Sys.getenv_opt "OCAML_AGENT_TOOL_TIMEOUT" with
  | None -> Ok 30
  | Some value -> (
    match int_of_string_opt value with
    | Some seconds when seconds > 0 -> Ok seconds
    | _ -> Error "OCAML_AGENT_TOOL_TIMEOUT must be a positive integer")

let execute ~session_dir ~id ~argv =
  if argv = [] then Error "no command supplied"
  else
    let* session_dir, workspace = canonical_workspace session_dir id in
    let* sandbox =
      match Sys.getenv_opt "OCAML_AGENT_SANDBOX" with
      | Some sandbox -> validate_sandbox sandbox
      | None -> Error "OCAML_AGENT_SANDBOX is not set"
    in
    let* timeout = timeout_seconds () in
    let* timeout_command = validate_executable "/usr/bin/timeout" in
    let* stdout_path = temp_file "ocaml-agent-stdout" ".txt" in
    let* stderr_path = temp_file "ocaml-agent-stderr" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove stdout_path; remove stderr_path)
      (fun () ->
        let command_args =
          [timeout_command; "--kill-after=5"; string_of_int timeout; sandbox; session_dir; workspace]
          @ argv
        in
        let command = String.concat " " (List.map Filename.quote command_args) in
        let status =
          Sys.command
            (command ^ " >" ^ Filename.quote stdout_path ^ " 2>" ^ Filename.quote stderr_path)
        in
        let* stdout = read_text stdout_path in
        let* stderr = read_text stderr_path in
        (* technical-debt: 1 MiB post-capture limit; add streaming truncation for larger tools. *)
        if String.length stdout > 1_048_576 || String.length stderr > 1_048_576 then
          Error "tool output exceeds 1 MiB"
        else Ok { stdout; stderr; exit_code = status })
