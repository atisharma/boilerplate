type t = {
  name : string;
  profile : string option;
  thinking : string option;
  tools : string list option;
  system_prompt_file : string option;
}

let ( let* ) = Result.bind

let starts_with prefix value =
  String.length prefix <= String.length value
  && String.sub value 0 (String.length prefix) = prefix

let role_label name = Printf.sprintf "subagent role %s" name

let invalid_name () = Error "invalid subagent role name"

let duplicate_name name =
  Error (Printf.sprintf "duplicate subagent role %s" name)

let expand_prompt_path name path =
  if starts_with "~/" path then
    match Sys.getenv_opt "HOME" with
    | Some home when home <> "" ->
      Ok (home ^ String.sub path 1 (String.length path - 1))
    | _ -> Error (role_label name ^ " system_prompt_file: ~ requires HOME")
  else Ok path

let parse_tools name json =
  match json with
  | None | Some `Null -> Ok None
  | Some (`List values) ->
    let rec loop acc = function
      | [] -> Ok (Some (List.rev acc))
      | `String value :: rest ->
        if value = "" then
          Error (role_label name ^ " tools entries must not be empty")
        else if String.contains value '\000' then
          Error (role_label name ^ " tools entries must not contain a NUL byte")
        else loop (value :: acc) rest
      | _ ->
        Error (role_label name ^ " tools must be an array of non-empty strings")
    in
    loop [] values
  | Some _ -> Error (role_label name ^ " tools must be an array of strings")

let parse_profile name json =
  match json with
  | None | Some `Null -> Ok None
  | Some (`String value) ->
    if Model_profile.valid_name value then Ok (Some value)
    else Error (role_label name ^ " has an invalid profile")
  | Some _ -> Error (role_label name ^ " profile must be a string")

let parse_thinking name json =
  match json with
  | None | Some `Null -> Ok None
  | Some (`String value) ->
    if Model_profile.valid_thinking value then Ok (Some value)
    else Error (role_label name ^ " has an invalid thinking level")
  | Some _ -> Error (role_label name ^ " thinking must be a string")

let parse_prompt_file name json =
  match json with
  | None | Some `Null -> Ok None
  | Some (`String value) ->
    if value = "" then
      Error (role_label name ^ " system_prompt_file must not be empty")
    else if String.contains value '\000' then
      Error (role_label name ^ " system_prompt_file must not contain a NUL byte")
    else
      let* value = expand_prompt_path name value in
      Ok (Some value)
  | Some _ -> Error (role_label name ^ " system_prompt_file must be a string")

let parse_role name json =
  if not (Model_profile.valid_name name) then invalid_name ()
  else
    match json with
    | `Assoc fields ->
      let allowed = ["profile"; "thinking"; "tools"; "system_prompt_file"] in
      let rec check_keys seen = function
        | [] -> Ok ()
        | (key, _) :: rest ->
          if List.mem key seen then
            Error (role_label name ^ " has a duplicate key")
          else if not (List.mem key allowed) then
            Error (role_label name ^ " has an unknown key")
          else check_keys (key :: seen) rest
      in
      let* () = check_keys [] fields in
      let* profile = parse_profile name (List.assoc_opt "profile" fields) in
      let* thinking = parse_thinking name (List.assoc_opt "thinking" fields) in
      let* tools = parse_tools name (List.assoc_opt "tools" fields) in
      let* system_prompt_file =
        parse_prompt_file name (List.assoc_opt "system_prompt_file" fields)
      in
      if profile = None && thinking = None && tools = None && system_prompt_file = None
      then Error (role_label name ^ " must have at least one field")
      else Ok { name; profile; thinking; tools; system_prompt_file }
    | _ -> Error (role_label name ^ " must be an object")

let parse_json json =
  match json with
  | `Assoc entries ->
    let rec loop seen acc = function
      | [] -> Ok (List.rev acc)
      | (name, value) :: rest ->
        if not (Model_profile.valid_name name) then invalid_name ()
        else if List.mem name seen then duplicate_name name
        else
          let* role = parse_role name value in
          loop (name :: seen) (role :: acc) rest
    in
    loop [] [] entries
  | _ -> Error "BOILERPLATE_SUBAGENTS must contain a JSON object of subagent roles"

let option_string = function Some value -> `String value | None -> `Null

let role_to_json role =
  role.name,
  `Assoc
    ["profile", option_string role.profile;
     "thinking", option_string role.thinking;
     "tools",
     (match role.tools with
      | None -> `Null
      | Some tools -> `List (List.map (fun tool -> `String tool) tools));
     "system_prompt_file", option_string role.system_prompt_file]

let encode roles =
  let json = `Assoc (List.map role_to_json roles) in
  match parse_json json with
  | Error error -> Error error
  | Ok normalized -> Ok (`Assoc (List.map role_to_json normalized))

let parse_env text =
  try
    match parse_json (Yojson.Basic.from_string text) with
    | Ok roles -> Ok roles
    | Error error -> Error ("invalid BOILERPLATE_SUBAGENTS: " ^ error)
  with Yojson.Json_error _ ->
    Error "invalid BOILERPLATE_SUBAGENTS: malformed JSON"

let env () =
  match Sys.getenv_opt "BOILERPLATE_SUBAGENTS" with
  | None | Some "" -> Ok []
  | Some text -> parse_env text

let all () = env ()

let to_json role =
  `Assoc
    ["name", `String role.name;
     "profile", option_string role.profile;
     "thinking", option_string role.thinking;
     "tools",
     (match role.tools with
     | None -> `Null
     | Some tools -> `List (List.map (fun tool -> `String tool) tools));
     "system_prompt_file", `Bool (role.system_prompt_file <> None)]

let find ~name =
  if not (Model_profile.valid_name name) then invalid_name ()
  else
    let* roles = env () in
    match List.find_opt (fun role -> role.name = name) roles with
    | Some role -> Ok role
    | None -> Error ("unknown subagent role: " ^ name)

let max_prompt_bytes = 1024 * 1024

let prompt_error role reason =
  Printf.sprintf "subagent role %s prompt %s" role.name reason

let read_prompt_fd role fd =
  let bytes = Bytes.create (max_prompt_bytes + 1) in
  let rec loop offset =
    if offset > max_prompt_bytes then
      Error (prompt_error role "exceeds 1 MiB (1048576 bytes)")
    else
      try
        let count = Unix.read fd bytes offset (max_prompt_bytes + 1 - offset) in
        if count = 0 then
          let text = Bytes.sub_string bytes 0 offset in
          if text = "" then Error (prompt_error role "file is empty")
          else if String.trim text = "" then
            Error (prompt_error role "file is whitespace-only")
          else Ok (Some text)
        else if offset + count > max_prompt_bytes then
          Error (prompt_error role "exceeds 1 MiB (1048576 bytes)")
        else loop (offset + count)
      with
      | Unix.Unix_error (Unix.EINTR, _, _) -> loop offset
      | Unix.Unix_error (error, _, _) ->
        Error
          (prompt_error role
             ("could not be read: " ^ Unix.error_message error))
  in
  loop 0

let load_prompt role =
  if not (Model_profile.valid_name role.name) then invalid_name ()
  else
    match role.system_prompt_file with
    | None -> Ok None
    | Some path ->
      if path = "" || String.contains path '\000' then
        Error (prompt_error role "file path is invalid")
      else
        let fd =
          try Ok (Unix.openfile path [Unix.O_RDONLY; Unix.O_NONBLOCK] 0) with
          | Unix.Unix_error (Unix.ENOENT, _, _) ->
            Error (prompt_error role "file is missing")
          | Unix.Unix_error (error, _, _) ->
            Error
              (prompt_error role
                 ("could not be opened: " ^ Unix.error_message error))
          | Sys_error _ -> Error (prompt_error role "could not be opened")
        in
        match fd with
        | Error error -> Error error
        | Ok fd ->
          Fun.protect
            ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
            (fun () ->
              try
                let stat = Unix.fstat fd in
                if stat.Unix.st_kind <> Unix.S_REG then
                  Error (prompt_error role "file must be regular")
                else if stat.Unix.st_size > max_prompt_bytes then
                  Error (prompt_error role "exceeds 1 MiB (1048576 bytes)")
                else read_prompt_fd role fd
              with Unix.Unix_error (error, _, _) ->
                Error
                  (prompt_error role
                     ("could not be inspected: " ^ Unix.error_message error)))
