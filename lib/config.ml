type value =
  | String of string
  | Integer of int
  | Boolean of bool
  | Array of value list

type assignment = string * value
type document = assignment list

let ( let* ) = Result.bind

(* Otoml values do not carry source positions. These lookups run only for
   errors: syntax errors already have positions, while duplicate and semantic
   errors can be located by reparsing line prefixes with Otoml. *)
let try_otoml text =
  try Otoml.Parser.from_string_result text with
  | Otoml.Type_error _ | Otoml.Duplicate_key _ | Otoml.Parse_error _
  | Invalid_argument _ ->
    Error "invalid TOML input"

let rec path_exists path toml =
  match path, toml with
  | [], _ -> true
  | key :: rest, Otoml.TomlTable entries -> (
    match List.assoc_opt key entries with
    | Some value -> path_exists rest value
    | None -> false)
  | _, _ -> false

let line_where text predicate =
  let length = String.length text in
  let rec loop offset line_no =
    if offset > length then None
    else
      let next =
        match String.index_from_opt text offset '\n' with
        | Some index -> index + 1
        | None -> length
      in
      let prefix = String.sub text 0 next in
      if predicate prefix then Some line_no
      else if next = length then None
      else loop next (line_no + 1)
  in
  loop 0 1

let line_of_path text path =
  line_where text (fun prefix ->
      match try_otoml prefix with
      | Ok toml -> path_exists path toml
      | Error _ -> false)

let line_of_error text error =
  line_where text (fun prefix ->
      match try_otoml prefix with
      | Error candidate -> candidate = error
      | Ok _ -> false)

let with_line line message =
  match line with
  | Some line -> Printf.sprintf "line %d: %s" line message
  | None -> message

let toml_value_error text path message =
  let key = String.concat "." path in
  let message = Printf.sprintf "%s: %s" key message in
  Error (with_line (line_of_path text path) message)

let scalar_of_toml text path = function
  | Otoml.TomlString value -> Ok (String value)
  | Otoml.TomlInteger value -> Ok (Integer value)
  | Otoml.TomlBoolean value -> Ok (Boolean value)
  | Otoml.TomlFloat _ -> toml_value_error text path "floats are not supported"
  | Otoml.TomlOffsetDateTime _ | Otoml.TomlLocalDateTime _ ->
    toml_value_error text path "datetimes are not supported"
  | Otoml.TomlLocalDate _ | Otoml.TomlLocalTime _ ->
    toml_value_error text path "dates and times are not supported"
  | Otoml.TomlArray _ -> toml_value_error text path "nested arrays are not supported"
  | Otoml.TomlTable _ -> toml_value_error text path "nested tables are not supported"
  | Otoml.TomlInlineTable _ ->
    toml_value_error text path "inline tables are not supported"
  | Otoml.TomlTableArray _ ->
    toml_value_error text path "arrays of tables are not supported"

let value_of_toml text path = function
  | Otoml.TomlArray elements ->
    let rec convert_elements = function
      | [] -> Ok []
      | element :: rest ->
        let* value = scalar_of_toml text path element in
        Result.map (fun values -> value :: values) (convert_elements rest)
    in
    Result.map (fun values -> Array values) (convert_elements elements)
  | value -> scalar_of_toml text path value

let is_named_table = function
  | "profiles" | "validation" | "subagents" -> true
  | _ -> false

let named_table_shape_error = function
  | "profiles" -> "profile table must be [profiles.<name>]"
  | "validation" -> "validation table must be [validation.<name>]"
  | "subagents" -> "subagent role table must be [subagents.<name>]"
  | _ -> assert false

let named_table_description = function
  | "profiles" -> "profile"
  | "validation" -> "validation"
  | "subagents" -> "subagent role"
  | _ -> assert false

let has_direct_values entries =
  List.exists
    (fun (_, value) ->
      match value with Otoml.TomlTable _ -> false | _ -> true)
    entries

let validate_named_table text path entries =
  let error message = Error (with_line (line_of_path text path) message) in
  match path with
  | [ kind ] when is_named_table kind ->
    if entries = [] || has_direct_values entries then
      error (kind ^ " table requires a name")
    else Ok ()
  | kind :: _ when is_named_table kind && List.length path <> 2 ->
    error (named_table_shape_error kind)
  | [ kind; _ ] when is_named_table kind && entries = [] ->
    error
      (Printf.sprintf "empty %s table %s" (named_table_description kind)
         (String.concat "." path))
  | _ -> Ok ()

let rec flatten text prefix entries =
  match entries with
  | [] -> Ok []
  | (key, value) :: rest ->
    let path = prefix @ [ key ] in
    let flat_key = String.concat "." path in
    match value with
    | Otoml.TomlTable children ->
      let* () = validate_named_table text path children in
      let* nested = flatten text path children in
      Result.map (fun tail -> nested @ tail) (flatten text prefix rest)
    | _ ->
      let* value = value_of_toml text path value in
      Result.map (fun tail -> (flat_key, value) :: tail)
        (flatten text prefix rest)

(* Otoml does not retain whether a parent table was explicit. Repeating the
   parent header distinguishes an explicit header from an implicit parent
   created by a child header. *)
let has_explicit_named_parent text kind =
  match Otoml.Parser.from_string_result (text ^ "\n[" ^ kind ^ "]\n") with
  | Error error ->
    let rec contains_fragment fragment = function
      | offset when offset + String.length fragment > String.length error -> false
      | offset ->
        String.sub error offset (String.length fragment) = fragment
        || contains_fragment fragment (offset + 1)
    in
    contains_fragment "defined more than once" 0
  | Ok _ -> false

let validate_explicit_named_parents text entries =
  let rec loop = function
    | [] -> Ok ()
    | kind :: rest -> (
      match List.assoc_opt kind entries with
      | Some (Otoml.TomlTable children)
        when children <> [] && not (has_direct_values children) ->
        if has_explicit_named_parent text kind then
          Error
            (with_line (line_of_path text [ kind ])
               (kind ^ " table requires a name"))
        else loop rest
      | _ -> loop rest)
  in
  loop [ "profiles"; "validation"; "subagents" ]

let rec check_duplicate_keys text seen = function
  | [] -> Ok ()
  | (key, _) :: rest ->
    if List.mem key seen then
      Error
        (with_line (line_of_path text (String.split_on_char '.' key))
           (Printf.sprintf "duplicate configuration key %s" key))
    else check_duplicate_keys text (key :: seen) rest

let parse text =
  try
    match Otoml.Parser.from_string_result text with
    | Error error ->
      let error =
        if String.starts_with ~prefix:"Syntax error on line" error then error
        else with_line (line_of_error text error) error
      in
      Error error
    | Ok (Otoml.TomlTable entries) ->
      let* () = validate_explicit_named_parents text entries in
      let* document = flatten text [] entries in
      let* () = check_duplicate_keys text [] document in
      Ok document
    | Ok _ -> Error "configuration root must be a TOML table"
  with
  | Otoml.Type_error _ -> Error "invalid TOML value"
  | Otoml.Duplicate_key error ->
    Error (with_line (line_of_error text error) error)

let parse_file path =
  try
    let channel = open_in_bin path in
    let text =
      Fun.protect
        ~finally:(fun () -> close_in channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    match parse text with
    | Ok document -> Ok document
    | Error error -> Error (Printf.sprintf "%s: %s" path error)
  with Sys_error message -> Error message

let string_value key = function
  | String value ->
    if String.contains value '\000' then Error (key ^ " contains a NUL byte")
    else Ok value
  | _ -> Error (key ^ " must be a string")

let positive_int_value key = function
  | Integer number when number > 0 -> Ok (string_of_int number)
  | Integer _ -> Error (key ^ " must be a positive integer")
  | _ -> Error (key ^ " must be an integer")

let string_array_value key = function
  | Array values ->
    let rec parse = function
      | [] -> Ok []
      | String argument :: rest when not (String.contains argument '\000') -> (
        match parse rest with
        | Error error -> Error error
        | Ok arguments -> Ok (argument :: arguments))
      | String _ :: _ -> Error (key ^ " contains a NUL byte")
      | _ :: _ -> Error (key ^ " must be an array of strings")
    in
    let* values = parse values in
    let* () =
      if key = "search.command" then (
        if values = [] then Error "search.command must not be an empty array"
        else
          match values with
          | executable :: _ when String.trim executable = "" ->
            Error "search.command executable must not be empty"
          | _ -> Ok ())
      else Ok ()
    in
    Ok (Yojson.Basic.to_string (`List (List.map (fun value -> `String value) values)))
  | _ -> Error (key ^ " must be an array of strings")

let non_negative_int_value key = function
  | Integer number when number >= 0 -> Ok (string_of_int number)
  | Integer _ -> Error (key ^ " must be a non-negative integer")
  | _ -> Error (key ^ " must be an integer")

let percent_value key = function
  | Integer number when number >= 1 && number <= 99 -> Ok (string_of_int number)
  | Integer _ -> Error (key ^ " must be an integer between 1 and 99")
  | _ -> Error (key ^ " must be an integer")

let boolean_value key = function
  | Boolean value -> Ok (string_of_bool value)
  | _ -> Error (key ^ " must be a boolean")

let color_value key = function
  | String value -> (
    match String.lowercase_ascii (String.trim value) with
    | "" -> Ok ""
    | "auto" -> Ok "auto"
    | "always" | "true" | "on" | "yes" -> Ok "always"
    | "never" | "false" | "off" | "no" -> Ok "never"
    | _ -> Error (key ^ " must be auto, always, or never"))
  | _ -> Error (key ^ " must be a string")

let schema =
  [
    ("agent.session_dir", "BOILERPLATE_SESSION_DIR", `String);
    ("agent.project_dir", "BOILERPLATE_PROJECT_DIR", `String);
    ("agent.project_read_only", "BOILERPLATE_PROJECT_READ_ONLY", `Boolean);
    ("agent.max_turns", "BOILERPLATE_MAX_TURNS", `Positive_int);
    ("agent.output_limit_retries", "BOILERPLATE_OUTPUT_LIMIT_RETRIES", `Non_negative_int);
    ("agent.max_identical_tool_failures", "BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES", `Non_negative_int);
    ("agent.auto_compact", "BOILERPLATE_AUTO_COMPACT", `Boolean);
    ("agent.auto_compact_percent", "BOILERPLATE_AUTO_COMPACT_PERCENT", `Percent);
    ("agent.auto_compact_keep_user_turns", "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS", `Non_negative_int);
    ("agent.auto_compact_max_tokens", "BOILERPLATE_AUTO_COMPACT_MAX_TOKENS", `Non_negative_int);
    ("agent.system_prompt_file", "BOILERPLATE_SYSTEM_PROMPT_FILE", `String);
    ("agent.append_system_prompt_file", "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE", `String);
    ("agent.context_dir", "BOILERPLATE_CONTEXT_DIR", `String);
    ("agent.docs_dir", "BOILERPLATE_DOCS_DIR", `String);
    ("models.registry", "BOILERPLATE_MODELS", `String);
    ("models.default", "BOILERPLATE_MODEL", `String);
    ("models.profile", "BOILERPLATE_PROFILE", `String);
    ("models.connect_timeout_seconds", "BOILERPLATE_MODEL_CONNECT_TIMEOUT", `Positive_int);
    ("models.timeout_seconds", "BOILERPLATE_MODEL_TIMEOUT", `Positive_int);
    ("sandbox.wrapper", "BOILERPLATE_SANDBOX", `String);
    ("sandbox.env_file", "BOILERPLATE_SANDBOX_ENV_FILE", `String);
    ("sandbox.tool_timeout_seconds", "BOILERPLATE_TOOL_TIMEOUT", `Positive_int);
    ("sandbox.network", "BOILERPLATE_SANDBOX_NETWORK", `String);
    ("sandbox.read_only_mounts", "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS", `String_array);
    ("sandbox.secrets_mounts", "BOILERPLATE_SANDBOX_SECRETS_MOUNTS", `String_array);
    ("sandbox.read_write_mounts", "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS", `String_array);
    ("sandbox.path_prepend", "BOILERPLATE_SANDBOX_PATH_PREPEND", `String_array);
    ("search.url", "BOILERPLATE_SEARCH_URL", `String);
    ("search.cache_dir", "BOILERPLATE_SEARCH_CACHE", `String);
    ("search.stats_path", "SEARCH_STATS_PATH", `String);
    ("search.command", "BOILERPLATE_SEARCH_COMMAND", `String_array);
    ("search.command_timeout_seconds", "BOILERPLATE_SEARCH_COMMAND_TIMEOUT", `Positive_int);
    ("search.kagi_api_key", "KAGI_API_KEY", `String);
    ("search.mojeek_api_key", "MOJEEK_API_KEY", `String);
    ("search.session_index.candidate_limit", "BOILERPLATE_SESSION_INDEX_CANDIDATES", `Positive_int);
    ("search.session_index.recency_weight_percent", "BOILERPLATE_SESSION_INDEX_RECENCY_WEIGHT_PERCENT", `Non_negative_int);
    ("search.session_index.half_life_days", "BOILERPLATE_SESSION_INDEX_HALF_LIFE_DAYS", `Positive_int);
    ("search.session_index.busy_timeout_seconds", "BOILERPLATE_SESSION_INDEX_BUSY_TIMEOUT", `Positive_int);
    ("rerank.endpoint", "BOILERPLATE_RERANK_URL", `String);
    ("rerank.endpoint_model", "BOILERPLATE_RERANK_MODEL", `String);
    ("rerank.endpoint_api_key", "BOILERPLATE_RERANK_API_KEY", `String);
    ("rerank.format", "BOILERPLATE_RERANK_FORMAT", `String);
    ("rerank.timeout_seconds", "BOILERPLATE_RERANK_TIMEOUT", `Positive_int);
    ("runtime.curl", "CURL", `String);
    ("runtime.pager", "PAGER", `String);
    ("inputs.skills", "BOILERPLATE_SKILLS", `String);
    ("inputs.memory", "BOILERPLATE_MEMORY", `String);
    ("subagent.timeout_seconds", "BOILERPLATE_SUBAGENT_TIMEOUT", `Positive_int);
    ("subagent.max_depth", "BOILERPLATE_SUBAGENT_MAX_DEPTH", `Positive_int);
    ("rpc.binary", "BOILERPLATE_BIN", `String);
    ("terminal.color", "BOILERPLATE_COLOR", `Color);
    ("terminal.input_prompt", "BOILERPLATE_INPUT_PROMPT", `String);
    ("terminal.agent_prefix", "BOILERPLATE_AGENT_PREFIX", `String);
    ("terminal.title_prefix", "BOILERPLATE_TITLE_PREFIX", `String);
    ("terminal.show_thinking", "BOILERPLATE_SHOW_THINKING", `Boolean);
  ]

let lookup_schema key =
  List.find_opt (fun (name, _, _) -> name = key) schema

let mapping_value kind key value =
  match kind with
  | `String -> string_value key value
  | `String_array -> string_array_value key value
  | `Positive_int -> positive_int_value key value
  | `Non_negative_int -> non_negative_int_value key value
  | `Percent -> percent_value key value
  | `Boolean -> boolean_value key value
  | `Color -> color_value key value

let starts_with prefix value =
  String.length prefix <= String.length value
  && String.sub value 0 (String.length prefix) = prefix

let expand_tilde key path =
  if path = "~" || starts_with "~/" path then
    match Sys.getenv_opt "HOME" with
    | Some home when home <> "" ->
      if path = "~" then Ok home
      else Ok (home ^ String.sub path 1 (String.length path - 1))
    | _ -> Error (key ^ ": ~ requires HOME")
  else Ok path

let path_string_keys =
  [ "agent.session_dir"; "agent.project_dir"; "agent.system_prompt_file";
    "agent.append_system_prompt_file"; "agent.context_dir"; "agent.docs_dir";
    "models.registry"; "sandbox.wrapper"; "sandbox.env_file"; "search.cache_dir";
    "search.stats_path"; "runtime.curl"; "inputs.skills"; "inputs.memory";
    "rpc.binary" ]

let path_array_keys =
  [ "sandbox.read_only_mounts"; "sandbox.read_write_mounts";
    "sandbox.secrets_mounts"; "sandbox.path_prepend" ]

let expand_json_array ?(first = false) key json =
  try
    match Yojson.Basic.from_string json with
    | `List values ->
      let rec loop index acc = function
        | [] -> Ok (List.rev acc)
        | value :: rest ->
          let* mapped =
            match value with
            | `String path when (not first) || index = 0 ->
              Result.map (fun path -> `String path) (expand_tilde key path)
            | other -> Ok other
          in
          loop (index + 1) (mapped :: acc) rest
      in
      let* values = loop 0 [] values in
      Ok (Yojson.Basic.to_string (`List values))
    | _ -> Ok json
  with Yojson.Json_error _ -> Ok json

let expand_mapped_value key value =
  if List.mem key path_string_keys then expand_tilde key value
  else if List.mem key path_array_keys then expand_json_array key value
  else if key = "search.command" then expand_json_array ~first:true key value
  else Ok value

let env_path_kinds =
  [ ("BOILERPLATE_SESSION_DIR", `String);
    ("BOILERPLATE_PROJECT_DIR", `String);
    ("BOILERPLATE_SYSTEM_PROMPT_FILE", `String);
    ("BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE", `String);
    ("BOILERPLATE_CONTEXT_DIR", `String);
    ("BOILERPLATE_DOCS_DIR", `String);
    ("BOILERPLATE_MODELS", `String);
    ("BOILERPLATE_SANDBOX", `String);
    ("BOILERPLATE_SANDBOX_ENV_FILE", `String);
    ("BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS", `Array);
    ("BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS", `Array);
    ("BOILERPLATE_SANDBOX_SECRETS_MOUNTS", `Array);
    ("BOILERPLATE_SANDBOX_PATH_PREPEND", `Array);
    ("BOILERPLATE_SEARCH_CACHE", `String);
    ("SEARCH_STATS_PATH", `String);
    ("BOILERPLATE_SEARCH_COMMAND", `Array_first);
    ("CURL", `String); ("BOILERPLATE_SKILLS", `String);
    ("BOILERPLATE_MEMORY", `String); ("BOILERPLATE_BIN", `String) ]

let expand_env_path name kind value =
  match kind with
  | `String -> expand_tilde name value
  | `Array -> expand_json_array name value
  | `Array_first -> expand_json_array ~first:true name value

let normalize_env_paths () =
  let rec loop = function
    | [] -> Ok ()
    | (name, kind) :: rest -> (
      match Sys.getenv_opt name with
      | None | Some "" -> loop rest
      | Some value ->
        let* expanded = expand_env_path name kind value in
        if expanded <> value then Unix.putenv name expanded;
        loop rest)
  in
  loop env_path_kinds

let profile_key key =
  match String.split_on_char '.' key with
  | ["profiles"; name; field] -> Some (name, field)
  | _ -> None

let add_profile_assignment groups (name, field, value) =
  let fields = match List.assoc_opt name groups with Some fields -> fields | None -> [] in
  if List.mem_assoc field fields then
    Error (Printf.sprintf "duplicate configuration key profiles.%s.%s" name field)
  else
    let fields = (field, `String value) :: fields in
    let groups = List.remove_assoc name groups in
    Ok ((name, fields) :: groups)

let profiles_json assignments =
  let rec loop groups = function
    | [] ->
      let groups =
        List.map (fun (name, fields) -> name, `Assoc fields) groups
      in
      (match Model_profile.parse_json (`Assoc groups) with
      | Error error -> Error error
      | Ok profiles -> Model_profile.encode profiles)
    | assignment :: rest -> (
      match add_profile_assignment groups assignment with
      | Error error -> Error error
      | Ok groups -> loop groups rest)
  in
  loop [] assignments

let validation_key key =
  match String.split_on_char '.' key with
  | ["validation"; name; field] -> Some (name, field)
  | _ -> None

let rec value_to_json = function
  | String value -> `String value
  | Integer value -> `Int value
  | Boolean value -> `Bool value
  | Array values -> `List (List.map value_to_json values)

let add_validation_assignment groups (name, field, value) =
  let fields = match List.assoc_opt name groups with Some fields -> fields | None -> [] in
  if List.mem_assoc field fields then
    Error (Printf.sprintf "duplicate configuration key validation.%s.%s" name field)
  else
    let fields = (field, value_to_json value) :: fields in
    let groups = List.remove_assoc name groups in
    Ok ((name, fields) :: groups)

let validation_json assignments =
  let rec loop groups = function
    | [] ->
      let groups = List.map (fun (name, fields) -> name, `Assoc fields) groups in
      let* rules = Validation.parse_json (`Assoc groups) in
      Result.map Yojson.Basic.to_string (Validation.encode rules)
    | assignment :: rest -> (
      match add_validation_assignment groups assignment with
      | Error error -> Error error
      | Ok groups -> loop groups rest)
  in
  loop [] assignments

let profile_mappings profile_assignments assignments =
  match profile_assignments with
  | [] -> Ok []
  | _ -> (
    match profiles_json (List.rev profile_assignments) with
    | Error error -> Error error
    | Ok json ->
      let has_default_profile =
        List.exists
          (fun (name, _, _) -> name = "default")
          profile_assignments
      in
      let default_assignment =
        if has_default_profile
           && not (List.mem_assoc "BOILERPLATE_PROFILE" assignments)
        then ["BOILERPLATE_PROFILE", "default"]
        else []
      in
      Ok
        (default_assignment
        @ ["BOILERPLATE_PROFILES", Yojson.Basic.to_string json]))

let validation_mappings validation_assignments =
  match validation_assignments with
  | [] -> Ok []
  | _ -> (
    match validation_json (List.rev validation_assignments) with
    | Error error -> Error error
    | Ok json -> Ok ["BOILERPLATE_VALIDATION", json])

let subagent_key key =
  match String.split_on_char '.' key with
  | ["subagents"; name; field] -> Some (name, field)
  | _ -> None

let add_subagent_assignment groups (name, field, value) =
  let fields = match List.assoc_opt name groups with Some fields -> fields | None -> [] in
  if List.mem_assoc field fields then
    Error (Printf.sprintf "duplicate configuration key subagents.%s.%s" name field)
  else
    let fields = (field, value_to_json value) :: fields in
    let groups = List.remove_assoc name groups in
    Ok ((name, fields) :: groups)

let subagent_json assignments =
  let rec loop groups = function
    | [] ->
      let groups = List.map (fun (name, fields) -> name, `Assoc fields) groups in
      let* roles = Subagent_role.parse_json (`Assoc groups) in
      Result.map Yojson.Basic.to_string (Subagent_role.encode roles)
    | assignment :: rest -> (
      match add_subagent_assignment groups assignment with
      | Error error -> Error error
      | Ok groups -> loop groups rest)
  in
  loop [] assignments

let subagent_mappings subagent_assignments =
  match subagent_assignments with
  | [] -> Ok []
  | _ -> (
    match subagent_json (List.rev subagent_assignments) with
    | Error error -> Error error
    | Ok json -> Ok ["BOILERPLATE_SUBAGENTS", json])

let mappings document =
  let rec loop seen profile_assignments validation_assignments subagent_assignments
      assignments = function
    | [] ->
      let* profiles = profile_mappings profile_assignments assignments in
      let* validations = validation_mappings validation_assignments in
      let* subagents = subagent_mappings subagent_assignments in
      Ok (List.rev assignments @ profiles @ validations @ subagents)
    | (key, value) :: rest -> (
      if List.mem key seen then
        Error (Printf.sprintf "duplicate configuration key %s" key)
      else
        match subagent_key key with
        | Some (name, field) ->
          if not (Model_profile.valid_name name) then Error "invalid subagent role name"
          else if
            not (List.mem field ["profile"; "thinking"; "tools"; "system_prompt_file"])
          then Error (Printf.sprintf "unknown configuration key %s" key)
          else
            loop (key :: seen) profile_assignments validation_assignments
              ((name, field, value) :: subagent_assignments) assignments rest
        | None -> (
          match profile_key key with
          | Some (name, field) ->
            if not (Model_profile.valid_name name) then
              Error (Printf.sprintf "invalid profile name %s" name)
            else if not (List.mem field ["provider"; "model"; "thinking"]) then
              Error (Printf.sprintf "unknown configuration key %s" key)
            else
              let* value = string_value key value in
              if value = "" then Error (key ^ " must not be empty") else
              if field = "thinking" && not (Model_profile.valid_thinking value) then
                Error (key ^ " has unsupported thinking level; expected off|minimal|low|medium|high|xhigh|max")
              else
                loop (key :: seen) ((name, field, value) :: profile_assignments)
                  validation_assignments subagent_assignments assignments rest
          | None -> (
            match validation_key key with
            | Some (name, field) ->
              if not (Model_profile.valid_name name) then
                Error (Printf.sprintf "invalid validation rule name %s" name)
              else if
                not
                  (List.mem field
                     ["stdin"; "block"; "timeout_seconds"; "extensions"; "command"])
              then Error (Printf.sprintf "unknown configuration key %s" key)
              else
                loop (key :: seen) profile_assignments
                  ((name, field, value) :: validation_assignments) subagent_assignments
                  assignments rest
            | None -> (
              match lookup_schema key with
              | None -> Error (Printf.sprintf "unknown configuration key %s" key)
              | Some (_, env_name, kind) ->
                let* mapped = mapping_value kind key value in
                let* mapped = expand_mapped_value key mapped in
                let* mapped =
                  if key = "sandbox.network" then
                    Result.map Network_policy.to_string (Network_policy.parse mapped)
                  else Ok mapped
                in
                let* () =
                  if key = "agent.project_dir" && String.trim mapped = "" then
                    Error "agent.project_dir must not be empty"
                  else if
                    key = "rerank.format"
                    && not (List.mem mapped ["auto"; "cohere"; "deepinfra"])
                  then Error "rerank.format must be auto, cohere, or deepinfra"
                  else if
                    key = "search.session_index.recency_weight_percent"
                    && int_of_string mapped > 100
                  then
                    Error
                      "search.session_index.recency_weight_percent must be at most 100"
                  else if
                    key = "search.session_index.candidate_limit"
                    && int_of_string mapped > 1000
                  then
                    Error
                      "search.session_index.candidate_limit must be at most 1000"
                  else if
                    key = "search.session_index.half_life_days"
                    && int_of_string mapped > 36500
                  then
                    Error
                      "search.session_index.half_life_days must be at most 36500"
                  else if
                    key = "search.session_index.busy_timeout_seconds"
                    && int_of_string mapped > 3600
                  then
                    Error
                      "search.session_index.busy_timeout_seconds must be at most 3600"
                  else Ok ()
                in
                loop (key :: seen) profile_assignments validation_assignments
                  subagent_assignments ((env_name, mapped) :: assignments) rest))))
  in
  loop [] [] [] [] [] document

let default_path () =
  match Sys.getenv_opt "XDG_CONFIG_HOME" with
  | Some directory when directory <> "" ->
    Some (Filename.concat directory "boilerplate/config.toml")
  | _ -> (
    match Sys.getenv_opt "HOME" with
    | Some home when home <> "" ->
      Some (Filename.concat home ".config/boilerplate/config.toml")
    | _ -> None)

let select_path = function
  | Some path when String.trim path <> "" -> Ok (Some path)
  | Some _ -> Error "configuration path must not be empty"
  | None -> (
    match Sys.getenv_opt "BOILERPLATE_CONFIG" with
    | Some "" -> Ok None
    | Some path when String.trim path <> "" -> Ok (Some path)
    | Some _ -> Error "configuration path must not be empty"
    | None -> (
      match default_path () with
      | Some path when Sys.file_exists path -> Ok (Some path)
      | _ -> Ok None))

let load ?path () =
  let* path = select_path path in
  match path with
  | None -> Ok (None, [])
  | Some path ->
    let* document = parse_file path in
    let* assignments =
      match mappings document with
      | Ok assignments -> Ok assignments
      | Error error -> Error (Printf.sprintf "%s: %s" path error)
    in
    Ok (Some path, assignments)

let validate_validation_configuration assignments =
  let* () =
    match Sys.getenv_opt "BOILERPLATE_VALIDATION" with
    | Some value when value <> "" ->
      let* _ = Validation.parse_env value in
      Ok ()
    | _ -> Ok ()
  in
  match List.assoc_opt "BOILERPLATE_VALIDATION" assignments with
  | Some value when value <> "" ->
    let* _ = Validation.parse_env value in
    Ok ()
  | _ -> Ok ()

let validate_subagent_configuration assignments =
  let* () =
    match Sys.getenv_opt "BOILERPLATE_SUBAGENTS" with
    | Some value when value <> "" ->
      let* _ = Subagent_role.parse_env value in
      Ok ()
    | _ -> Ok ()
  in
  match List.assoc_opt "BOILERPLATE_SUBAGENTS" assignments with
  | Some value when value <> "" ->
    let* _ = Subagent_role.parse_env value in
    Ok ()
  | _ -> Ok ()

let apply ?path () =
  let* path, assignments = load ?path () in
  let* () = validate_validation_configuration assignments in
  let* () = validate_subagent_configuration assignments in
  (match path with
  | Some path -> Unix.putenv "BOILERPLATE_CONFIG" path
  | None -> ());
  List.iter
    (fun (name, value) ->
      match Sys.getenv_opt name with
      | None | Some "" ->
        if value <> "" then Unix.putenv name value
      | Some _ -> ())
    assignments;
  let* () = normalize_env_paths () in
  let* _ = Validation.env () in
  let* _ = Subagent_role.env () in
  let* policy = Network_policy.of_env () in
  Unix.putenv "BOILERPLATE_SANDBOX_NETWORK" (Network_policy.to_string policy);
  Ok path
