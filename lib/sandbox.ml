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
              if canonical = "/" then Error (name ^ " must not mount /")
              else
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

let overlaps left right =
  Project.path_within left right || Project.path_within right left

let system_mount_roots =
  [ "/usr"; "/bin"; "/sbin"; "/lib"; "/lib64"; "/etc";
    "/proc"; "/dev"; "/tmp" ]

let validate_mount_policy ~project ~session_dir ~docs_root read_only read_write secrets =
  let all = read_only @ read_write @ secrets in
  let* () =
    match
      List.find_opt
        (fun path -> List.exists (fun root -> overlaps path root) system_mount_roots)
        all
    with
    | Some path -> Error ("sandbox mount overlaps a system mount: " ^ path)
    | None -> Ok ()
  in
  let* () =
    match
      List.find_opt
        (fun path ->
          (match session_dir with
           | Some directory -> overlaps path directory
           | None -> false)
          || match project with
             | Some attachment -> overlaps path attachment.Project.directory
             | None -> false)
        all
    with
    | Some path ->
      Error ("sandbox mount overlaps the project or session directory: " ^ path)
    | None -> Ok ()
  in
  let* () =
    let protected =
      Docs.sandbox_mount
      :: (match docs_root with Some root -> [root] | None -> [])
    in
    match
      List.find_opt
        (fun path -> List.exists (overlaps path) protected)
        all
    with
    | Some path -> Error ("sandbox mount overlaps documentation path: " ^ path)
    | None -> Ok ()
  in
  let rec unique = function
    | [] -> Ok ()
    | path :: rest ->
      if List.exists (overlaps path) rest then
        Error ("sandbox mounts overlap: " ^ path)
      else unique rest
  in
  unique all

let validate_docs_policy ~session_dir root =
  let forbidden = ["/etc"; "/proc"; "/dev"] in
  if root = "/" then Error "documentation directory must not be /"
  else if List.exists (fun system -> overlaps root system) forbidden then
    Error ("documentation directory overlaps a system mount: " ^ root)
  else if (match session_dir with
           | Some directory -> overlaps root directory
           | None -> false) then
    Error ("documentation directory overlaps the session directory: " ^ root)
  else if overlaps root Docs.sandbox_mount then
    Error ("documentation directory overlaps the documentation mount: " ^ root)
  else Ok ()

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
  let* project = Project.of_env () in
  let* docs_dir =
    match Docs.resolve () with
    | Error error -> Error error
    | Ok docs_dir -> Ok docs_dir
  in
  let* () =
    match docs_dir with
    | Some root -> validate_docs_policy ~session_dir root
    | None -> Ok ()
  in
  let* read_only = parse_mount_list "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" in
  let* read_write = parse_mount_list "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" in
  let* secrets = parse_mount_list "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" in
  let* () =
    validate_mount_policy ~project ~session_dir ~docs_root:docs_dir
      read_only read_write secrets
  in
  let* _path_prepend =
    parse_path_prepend (read_only @ read_write @ secrets)
  in
  let configured path = { path; access = "read-only"; kind = "configured" } in
  let writable path = { path; access = "read-write"; kind = "configured" } in
  let secret path = { path; access = "read-only"; kind = "secrets" } in
  Ok (List.map configured read_only @ List.map writable read_write
      @ List.map secret secrets)

let run ~timeout_seconds ~session_dir ~id ~argv =
  if argv = [] then Error "no command supplied"
  else
    let* timeout =
      match timeout_seconds with
      | Some seconds when seconds > 0 -> Ok seconds
      | Some _ -> Error "timeout_seconds must be a positive integer"
      | None -> Util.timeout_seconds ~env:"BOILERPLATE_TOOL_TIMEOUT" ~default:30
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
    let* results_dir = canonical_results_directory ~session_dir ~id in
    let* network = Network_policy.of_env () in
    let* docs_dir =
      match Docs.resolve () with
      | Error error -> Error error
      | Ok None -> Ok None
      | Ok (Some root) ->
        let* () = validate_docs_policy ~session_dir:(Some session_dir) root in
        let host_root =
          match project with
          | Some attachment -> attachment.Project.directory
          | None -> workspace
        in
        let mounted_path = Filename.concat host_root Docs.mount_name in
        if root = host_root then
          Error "documentation directory must not be the workspace itself"
        else if entry_exists mounted_path then
          Error
            (Printf.sprintf
               "documentation mount %s collides with workspace path %s"
               Docs.mount_name mounted_path)
        else Ok (Some root)
    in
    let* read_only_mounts = parse_mount_list "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" in
    let* read_write_mounts = parse_mount_list "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" in
    let* secrets_mounts = parse_mount_list "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" in
    let* () =
      validate_mount_policy ~project ~session_dir:(Some session_dir) ~docs_root:docs_dir
        read_only_mounts read_write_mounts secrets_mounts
    in
    let* path_prepend =
      parse_path_prepend (read_only_mounts @ read_write_mounts @ secrets_mounts)
    in
    let* sandbox =
      match Sys.getenv_opt "BOILERPLATE_SANDBOX" with
      | Some sandbox -> validate_sandbox sandbox
      | None -> Error "BOILERPLATE_SANDBOX is not set"
    in
    let* timeout_command =
      Util.validate_executable ~label:"/usr/bin/timeout" "/usr/bin/timeout"
    in
    let* stderr_path = Util.temp_file "boilerplate-stderr" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove stderr_path)
      (fun () ->
        let command_args =
          [timeout_command; "--kill-after=5"; string_of_int timeout; sandbox; session_dir; workspace]
          @ argv
        in
        let stdout_accumulator = make_bounded_accumulator () in
        let sandbox_env =
          [ ("BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS",
             String.concat "\n" (read_only_mounts @ secrets_mounts));
            ("BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS",
             String.concat "\n" read_write_mounts);
            ("BOILERPLATE_SANDBOX_SECRETS_MOUNTS",
             Yojson.Basic.to_string
               (`List (List.map (fun path -> `String path) secrets_mounts)));
            ("BOILERPLATE_SANDBOX_NETWORK", Network_policy.to_string network);
            ("BOILERPLATE_SANDBOX_PATH_PREPEND", String.concat "\n" path_prepend);
            ("BOILERPLATE_RESULTS_DIR",
             match results_dir with Some path -> path | None -> "") ]
          @
          match docs_dir with
          | Some root -> [ ("BOILERPLATE_DOCS_DIR", root) ]
          | None -> []
        in
        let* status =
          Process.run ~env:sandbox_env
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
