type t = {
  name : string;
  stdin : bool;
  block : bool;
  timeout_seconds : int;
  extensions : string list;
  command : string list;
}

let ( let* ) = Result.bind

let starts_with prefix value =
  String.length prefix <= String.length value
  && String.sub value 0 (String.length prefix) = prefix

let contains text fragment =
  let length = String.length fragment in
  let text_length = String.length text in
  let rec loop index =
    index + length <= text_length
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let replace_all text fragment replacement =
  let fragment_length = String.length fragment in
  let rec find index =
    if index + fragment_length > String.length text then None
    else if String.sub text index fragment_length = fragment then Some index
    else find (index + 1)
  in
  let buffer = Buffer.create (String.length text) in
  let rec loop offset =
    match find offset with
    | None ->
      Buffer.add_substring buffer text offset
        (String.length text - offset);
      Buffer.contents buffer
    | Some index ->
      Buffer.add_substring buffer text offset (index - offset);
      Buffer.add_string buffer replacement;
      loop (index + fragment_length)
  in
  loop 0

let parse_extensions name = function
  | `List [] -> Error (Printf.sprintf "validation %s extensions must not be empty" name)
  | `List values ->
    let rec loop acc = function
      | [] -> Ok (List.rev acc)
      | `String extension :: rest ->
        if not (starts_with "." extension) then
          Error
            (Printf.sprintf
               "validation %s extensions must start with '.'" name)
        else if String.contains extension '/' then
          Error
            (Printf.sprintf "validation %s extensions must not contain a slash" name)
        else if String.contains extension '\000' then
          Error
            (Printf.sprintf "validation %s extensions must not contain a NUL byte" name)
        else loop (extension :: acc) rest
      | _ ->
        Error
          (Printf.sprintf "validation %s extensions must be an array of strings" name)
    in
    loop [] values
  | _ -> Error (Printf.sprintf "validation %s extensions must be an array of strings" name)

let parse_command name = function
  | `List [] -> Error (Printf.sprintf "validation %s command must not be empty" name)
  | `List values ->
    let rec loop acc = function
      | [] -> Ok (List.rev acc)
      | `String argument :: rest ->
        if String.contains argument '\000' then
          Error
            (Printf.sprintf "validation %s command must not contain a NUL byte" name)
        else loop (argument :: acc) rest
      | _ ->
        Error (Printf.sprintf "validation %s command must be an array of strings" name)
    in
    let* command = loop [] values in
    (match command with
     | executable :: _ when String.trim executable = "" ->
       Error (Printf.sprintf "validation %s command executable must not be empty" name)
     | _ -> Ok command)
  | _ -> Error (Printf.sprintf "validation %s command must be an array of strings" name)

let expand_command name command =
  match command with
  | executable :: arguments when starts_with "~/" executable -> (
    match Sys.getenv_opt "HOME" with
    | Some home when home <> "" ->
      let executable = home ^ String.sub executable 1 (String.length executable - 1) in
      Ok (executable :: arguments)
    | _ ->
      Error
        (Printf.sprintf "validation %s command: ~ requires HOME" name))
  | _ -> Ok command

let parse_rule name json =
  if not (Model_profile.valid_name name) then
    Error (Printf.sprintf "invalid validation rule name %s" name)
  else
    match json with
    | `Assoc fields ->
      let allowed = ["stdin"; "block"; "timeout_seconds"; "extensions"; "command"] in
      let rec check_keys seen = function
        | [] -> Ok ()
        | (key, _) :: rest ->
          if List.mem key seen then
            Error
              (Printf.sprintf "validation %s has duplicate key %s" name key)
          else if not (List.mem key allowed) then
            Error
              (Printf.sprintf "validation %s has unknown key %s" name key)
          else check_keys (key :: seen) rest
      in
      let* () = check_keys [] fields in
      let boolean_field field default =
        match List.assoc_opt field fields with
        | None -> Ok default
        | Some (`Bool value) -> Ok value
        | Some _ ->
          Error (Printf.sprintf "validation %s field %s must be a boolean" name field)
      in
      let* stdin = boolean_field "stdin" false in
      let* block = boolean_field "block" true in
      let* timeout_seconds =
        match List.assoc_opt "timeout_seconds" fields with
        | None -> Ok 30
        | Some (`Int value) when value > 0 -> Ok value
        | Some (`Int _) ->
          Error
            (Printf.sprintf
               "validation %s field timeout_seconds must be a positive integer" name)
        | Some _ ->
          Error
            (Printf.sprintf
               "validation %s field timeout_seconds must be an integer" name)
      in
      let* extensions =
        match List.assoc_opt "extensions" fields with
        | None -> Error (Printf.sprintf "validation %s is missing field extensions" name)
        | Some json -> parse_extensions name json
      in
      let* command =
        match List.assoc_opt "command" fields with
        | None -> Error (Printf.sprintf "validation %s is missing field command" name)
        | Some json -> parse_command name json
      in
      if not stdin
         && not
              (List.exists (fun argument -> contains argument "{file}") (List.tl command))
      then
        Error
          (Printf.sprintf
             "validation %s command requires a {file} placeholder when stdin=false"
             name)
      else
        let* command = expand_command name command in
        Ok { name; stdin; block; timeout_seconds; extensions; command }
    | _ -> Error (Printf.sprintf "validation %s must be an object" name)

let parse_json json =
  match json with
  | `Assoc entries ->
    let rec loop seen acc = function
      | [] -> Ok (List.rev acc)
      | (name, value) :: rest ->
        if List.mem name seen then
          Error (Printf.sprintf "duplicate validation rule %s" name)
        else
          let* rule = parse_rule name value in
          loop (name :: seen) (rule :: acc) rest
    in
    loop [] [] entries
  | _ -> Error "validation configuration must be a JSON object of rules"

let rule_to_json rule =
  rule.name,
  `Assoc
    [ "stdin", `Bool rule.stdin;
      "block", `Bool rule.block;
      "timeout_seconds", `Int rule.timeout_seconds;
      "extensions", `List (List.map (fun extension -> `String extension) rule.extensions);
      "command", `List (List.map (fun argument -> `String argument) rule.command) ]

let encode rules =
  let json = `Assoc (List.map rule_to_json rules) in
  match parse_json json with
  | Error error -> Error error
  | Ok normalized -> Ok (`Assoc (List.map rule_to_json normalized))

let parse_env text =
  try
    let json = Yojson.Basic.from_string text in
    match parse_json json with
    | Ok rules -> Ok rules
    | Error error -> Error ("invalid BOILERPLATE_VALIDATION: " ^ error)
  with Yojson.Json_error _ ->
    Error "invalid BOILERPLATE_VALIDATION: malformed JSON"

let env () =
  match Sys.getenv_opt "BOILERPLATE_VALIDATION" with
  | None | Some "" -> Ok []
  | Some text -> parse_env text

let max_diagnostic_bytes = 8192
let diagnostic_marker = "\n[validation output truncated]"

let rec safe_cut text index =
  if index <= 0 then 0
  else
    let code = Char.code text.[index] in
    if code land 0xc0 = 0x80 then safe_cut text (index - 1) else index

let truncate_diagnostic text =
  if String.length text <= max_diagnostic_bytes then text
  else
    let prefix_length = max_diagnostic_bytes - String.length diagnostic_marker in
    String.sub text 0 (safe_cut text prefix_length) ^ diagnostic_marker

let read_bounded path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let length = in_channel_length channel in
        let count = min length (max_diagnostic_bytes + 1) in
        let text = really_input_string channel count in
        if length > max_diagnostic_bytes then truncate_diagnostic text else text)
    |> fun text -> Ok text
  with Sys_error message -> Error ("could not read validator output: " ^ message)
  | End_of_file -> Error "could not read validator output: unexpected end of file"

let remove path = try Unix.unlink path with Unix.Unix_error _ | Sys_error _ -> ()

let with_temp_file prefix suffix f =
  match Util.temp_file prefix suffix with
  | Error error -> Error error
  | Ok path ->
    Fun.protect
      ~finally:(fun () -> remove path)
      (fun () -> f path)

let write_temp path content =
  try Util.write_text ~chmod:0o600 path content with
  | Unix.Unix_error (error, _, _) ->
    Error ("could not write validation temporary file: " ^ Unix.error_message error)
  | Sys_error message -> Error ("could not write validation temporary file: " ^ message)

let runnable path =
  try
    if (Unix.stat path).Unix.st_kind <> Unix.S_REG then Error "not a regular file"
    else (
      Unix.access path [Unix.X_OK];
      Ok path)
  with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

let resolve_executable executable =
  if String.contains executable '/' then runnable executable
  else
    let directories =
      match Sys.getenv_opt "PATH" with
      | Some path -> String.split_on_char ':' path
      | None -> ["/bin"; "/usr/bin"]
    in
    let rec search = function
      | [] -> Error "executable was not found on PATH"
      | directory :: rest ->
        let candidate =
          Filename.concat (if directory = "" then "." else directory) executable
        in
        (match runnable candidate with
         | Ok path -> Ok path
         | Error _ -> search rest)
    in
    search directories

let combine_output stdout stderr =
  if stdout = "" then stderr
  else if stderr = "" then stdout
  else
    let separator =
      if stdout.[String.length stdout - 1] = '\n' then "" else "\n"
    in
    stdout ^ separator ^ stderr

let status_diagnostic rule status stdout stderr =
  let output = combine_output stdout stderr in
  if status = 124 || status = 137 then
    let timeout = Printf.sprintf "validator timed out after %d seconds" rule.timeout_seconds in
    if output = "" then timeout else timeout ^ ": " ^ output
  else if status = 125 || status = 126 || status = 127 then
    let launch = Printf.sprintf "could not launch validator (exit status %d)" status in
    if output = "" then launch else launch ^ ": " ^ output
  else if output = "" then Printf.sprintf "validator exited with status %d" status
  else output

let run_rule_inner ~content ~extension rule =
  match resolve_executable (List.hd rule.command) with
  | Error error -> Error ("could not launch validator: " ^ error)
  | Ok executable -> (
    match Util.validate_executable ~label:"/usr/bin/timeout" "/usr/bin/timeout" with
    | Error error -> Error ("could not launch validator: " ^ error)
    | Ok timeout_command -> (
      with_temp_file "boilerplate-validation" extension (fun input ->
        let* () = write_temp input content in
        with_temp_file "boilerplate-validation-stdout" ".txt" (fun stdout_path ->
          with_temp_file "boilerplate-validation-stderr" ".txt" (fun stderr_path ->
            let arguments =
              [ timeout_command; "--kill-after=5";
                string_of_int rule.timeout_seconds; executable ]
              @ List.map
                  (fun argument -> replace_all argument "{file}" input)
                  (List.tl rule.command)
            in
            match
              Process.run
                ~stdin:(if rule.stdin then input else "/dev/null")
                ~stdout:stdout_path ~stderr:stderr_path arguments
            with
            | Error error -> Error ("could not launch validator: " ^ error)
            | Ok 0 -> Ok None
            | Ok status ->
              let* stdout = read_bounded stdout_path in
              let* stderr = read_bounded stderr_path in
              let diagnostic = status_diagnostic rule status stdout stderr in
              if status = 124 || status = 137 || status = 125 || status = 126
                 || status = 127 || rule.block
              then Error diagnostic
              else
                Ok
                  (Some
                     (Printf.sprintf "validation warning %s: %s" rule.name diagnostic)))))))

let run_rule ~content ~extension rule =
  match run_rule_inner ~content ~extension rule with
  | Error diagnostic ->
    Error (Printf.sprintf "validation %s failed: %s" rule.name diagnostic)
  | Ok result -> Ok result

let validate_content ~path ~content =
  let* rules = env () in
  let rules = List.sort (fun left right -> String.compare left.name right.name) rules in
  let rec loop warnings = function
    | [] -> Ok (List.rev warnings)
    | rule :: rest -> (
      match
        List.find_opt
          (fun extension -> Filename.check_suffix path extension)
          rule.extensions
      with
      | None -> loop warnings rest
      | Some extension -> (
        match run_rule ~content ~extension rule with
        | Error error -> Error error
        | Ok None -> loop warnings rest
        | Ok (Some warning) -> loop (warning :: warnings) rest))
  in
  loop [] rules
