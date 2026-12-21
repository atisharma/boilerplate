type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
}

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

let execute ~session_dir ~id ~argv =
  if argv = [] then Error "no command supplied"
  else
    let* session_dir, workspace = canonical_workspace session_dir id in
    let* sandbox =
      match Sys.getenv_opt "OCAML_AGENT_SANDBOX" with
      | Some sandbox -> validate_sandbox sandbox
      | None -> Error "OCAML_AGENT_SANDBOX is not set"
    in
    let* timeout =
      Util.timeout_seconds ~env:"OCAML_AGENT_TOOL_TIMEOUT" ~default:30
    in
    let* timeout_command =
      Util.validate_executable ~label:"/usr/bin/timeout" "/usr/bin/timeout"
    in
    let* stdout_path = Util.temp_file "ocaml-agent-stdout" ".txt" in
    let* stderr_path = Util.temp_file "ocaml-agent-stderr" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove stdout_path; remove stderr_path)
      (fun () ->
        let command_args =
          [timeout_command; "--kill-after=5"; string_of_int timeout; sandbox; session_dir; workspace]
          @ argv
        in
        let* status =
          Process.run ~stdout:stdout_path ~stderr:stderr_path command_args
        in
        let* stdout = Util.read_text stdout_path in
        let* stderr = Util.read_text stderr_path in
        (* technical-debt: 1 MiB post-capture limit; add streaming truncation for larger tools. *)
        if String.length stdout > 1_048_576 || String.length stderr > 1_048_576 then
          Error "tool output exceeds 1 MiB"
        else Ok { stdout; stderr; exit_code = status })
