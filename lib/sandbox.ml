type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
  truncated : bool;
}

type capability = {
  execute :
    session_dir:string -> id:string -> argv:string list -> (output, string) result;
  execute_with_timeout :
    session_dir:string -> id:string -> timeout_seconds:int -> argv:string list ->
    (output, string) result;
}

let max_output_bytes = 1_048_576
let output_truncated_marker = "\n[output truncated]"

type bounded_accumulator = {
  buffer : Buffer.t;
  mutable overflow : bool;
}

let make_bounded_accumulator () =
  { buffer = Buffer.create 4096; overflow = false }

let add_bounded accumulator chunk =
  if not accumulator.overflow then (
    let available = max_output_bytes - Buffer.length accumulator.buffer in
    let count = min available (String.length chunk) in
    if count > 0 then Buffer.add_substring accumulator.buffer chunk 0 count;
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

let run ~timeout_seconds ~session_dir ~id ~argv =
  if argv = [] then Error "no command supplied"
  else
    let* timeout =
      match timeout_seconds with
      | Some seconds when seconds > 0 -> Ok seconds
      | Some _ -> Error "timeout_seconds must be a positive integer"
      | None -> Util.timeout_seconds ~env:"OCAML_AGENT_TOOL_TIMEOUT" ~default:30
    in
    let* project = Project.of_env () in
    let* session_dir, workspace =
      match project with
      | Some attachment -> (
        let* session_dir = canonical_directory session_dir in
        let* () = Project.validate_session_dir attachment ~session_dir in
        Ok (session_dir, Filename.concat session_dir (id ^ ".workspace")))
      | None -> canonical_workspace session_dir id
    in
    let* sandbox =
      match Sys.getenv_opt "OCAML_AGENT_SANDBOX" with
      | Some sandbox -> validate_sandbox sandbox
      | None -> Error "OCAML_AGENT_SANDBOX is not set"
    in
    let* timeout_command =
      Util.validate_executable ~label:"/usr/bin/timeout" "/usr/bin/timeout"
    in
    let* stderr_path = Util.temp_file "ocaml-agent-stderr" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove stderr_path)
      (fun () ->
        let command_args =
          [timeout_command; "--kill-after=5"; string_of_int timeout; sandbox; session_dir; workspace]
          @ argv
        in
        let stdout_accumulator = make_bounded_accumulator () in
        let* status =
          Process.run
            ~on_stdout:(add_bounded stdout_accumulator)
            ~stderr:stderr_path command_args
        in
        let stdout, stdout_truncated = finish_bounded stdout_accumulator in
        let* stderr, stderr_truncated = read_bounded_file stderr_path in
        Ok
          { stdout; stderr; exit_code = status;
            truncated = stdout_truncated || stderr_truncated })

let execute ~session_dir ~id ~argv =
  run ~timeout_seconds:None ~session_dir ~id ~argv

let execute_with_timeout ~session_dir ~id ~timeout_seconds ~argv =
  run ~timeout_seconds:(Some timeout_seconds) ~session_dir ~id ~argv

let default_capability : capability = { execute; execute_with_timeout }
