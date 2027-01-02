type subagent = { parent_id : string; depth : int }

type subagent_config = {
  agent : string option;
  allowed_tools : string list option;
  profile : string option;
  thinking : string option;
}

type header = {
  raw : Jsonl.value;
  id : string;
  version : int;
  cwd : string option;
  network : string option;
  subagent : subagent option;
  subagent_config : subagent_config option;
}

type entry = {
  raw : Jsonl.value;
  id : string option;
  parent_id : string option;
  kind : string;
}

type t = {
  header : header;
  entries : entry list;
  hidden_unicode : Hidden_unicode.report;
}

let ( let* ) = Result.bind



let int_field name json =
  match Util.field name json with
  | Some (`Int value) -> Some value
  | _ -> None

let optional_string_field name json =
  match Util.field name json with
  | None | Some `Null -> Ok None
  | Some (`String value) -> Ok (Some value)
  | _ -> Error (Printf.sprintf "field %s must be a string or null" name)

let parse_subagent json =
  match Util.field "subagent" json with
  | None -> Ok None
  | Some (`Assoc fields) -> (
    match List.assoc_opt "parentId" fields with
    | Some (`String parent_id) when parent_id <> "" -> (
      match List.assoc_opt "depth" fields with
      | Some (`Int depth) when depth >= 1 -> Ok (Some { parent_id; depth })
      | _ ->
        Error "invalid session header subagent: depth must be an integer >= 1")
    | _ ->
      Error "invalid session header subagent: parentId must be a non-empty string")
  | Some _ ->
    Error "invalid session header subagent: expected an object"

let optional_subagent_string fields name =
  match List.assoc_opt name fields with
  | None | Some `Null -> Ok None
  | Some (`String value) -> Ok (Some value)
  | _ ->
    Error
      (Printf.sprintf
         "invalid session header subagent: %s must be a string or null" name)

let parse_subagent_tools fields =
  match List.assoc_opt "allowed_tools" fields with
  | None | Some `Null -> Ok None
  | Some (`List values) ->
    let rec parse acc = function
      | [] -> Ok (Some (List.rev acc))
      | `String name :: rest -> parse (name :: acc) rest
      | _ ->
        Error "invalid session header subagent: allowed_tools must be an array of strings or null"
    in
    parse [] values
  | _ ->
    Error "invalid session header subagent: allowed_tools must be an array of strings or null"

let parse_subagent_config json =
  match Util.field "subagent" json with
  | None -> Ok None
  | Some (`Assoc fields) ->
    let keys = ["agent"; "allowed_tools"; "profile"; "thinking"] in
    if not (List.exists (fun key -> List.mem_assoc key fields) keys) then Ok None
    else
      let* agent = optional_subagent_string fields "agent" in
      let* allowed_tools = parse_subagent_tools fields in
      let* profile = optional_subagent_string fields "profile" in
      let* thinking = optional_subagent_string fields "thinking" in
      Ok (Some { agent; allowed_tools; profile; thinking })
  | Some _ -> Ok None

let parse_header (value : Jsonl.value) =
  match Util.string_field "type" value.json with
  | Some "session" -> (
    match Util.string_field "id" value.json, int_field "version" value.json with
    | Some id, Some version when List.mem version [1; 2; 3] -> (
      let* cwd =
        match optional_string_field "cwd" value.json with
        | Ok cwd -> Ok cwd
        | Error error -> Error ("invalid session header cwd: " ^ error)
      in
      let* network =
        match optional_string_field "network" value.json with
        | Ok network -> Ok network
        | Error error -> Error ("invalid session header network: " ^ error)
      in
      let* () =
        match network with
        | Some mode -> (
          match Network_policy.parse mode with
          | Ok _ -> Ok ()
          | Error error -> Error ("invalid session header network: " ^ error))
        | None -> Ok ()
      in
      let* subagent = parse_subagent value.json in
      let* subagent_config = parse_subagent_config value.json in
      Ok { raw = value; id; version; cwd; network; subagent; subagent_config })
    | Some _, Some _ -> Error "unsupported session header version"
    | _ -> Error "session header requires string id and integer version")
  | _ -> Error "first JSONL record must be a session header"

let parse_entry (value : Jsonl.value) =
  match Util.string_field "type" value.json with
  | None -> Error (Printf.sprintf "JSONL line %d has no entry type" value.line)
  | Some kind -> (
    match optional_string_field "id" value.json with
    | Error error -> Error error
    | Ok id -> (
      match optional_string_field "parentId" value.json with
      | Error error -> Error error
      | Ok parent_id -> Ok { raw = value; id; parent_id; kind }))

type reference =
  | Compaction_reference of string
  | Rollback_reference of string
  | Context_edit_reference of string

let reference_of_entry (entry : entry) =
  match entry.kind with
  | "compaction" -> (
    match Util.field "firstKeptEntryId" entry.raw.json with
    | Some (`String target) -> Ok (Some (Compaction_reference target))
    | _ -> Error "compaction entry requires string firstKeptEntryId")
  | "custom" ->
    if Util.string_field "customType" entry.raw.json
       = Some "boilerplate.rollback"
    then
      match Util.field "data" entry.raw.json with
      | Some (`Assoc data) -> (
        match List.assoc_opt "targetId" data with
        | Some (`String target) -> Ok (Some (Rollback_reference target))
        | _ -> Error "rollback entry requires string data.targetId")
      | _ -> Error "rollback entry requires object data"
    else Ok None
  | "context_edit" -> (
    match Util.field "targetId" entry.raw.json with
    | Some (`String target) -> (
      match Util.field "replacement" entry.raw.json with
      | None -> Error "context_edit entry requires replacement"
      | Some `Null -> Ok (Some (Context_edit_reference target))
      | Some (`Assoc fields) when List.mem_assoc "content" fields ->
        Ok (Some (Context_edit_reference target))
      | Some (`Assoc _) -> Error "context_edit replacement requires content"
      | Some _ ->
        Error "context_edit replacement must be null or an object with content")
    | _ -> Error "context_edit entry requires string targetId")
  | _ -> Ok None

let reference_label = function
  | Compaction_reference _ -> "compaction"
  | Rollback_reference _ -> "rollback"
  | Context_edit_reference _ -> "context_edit"

let reference_target = function
  | Compaction_reference target
  | Rollback_reference target
  | Context_edit_reference target -> target

let entry_table entries =
  let table = Hashtbl.create 64 in
  List.iter
    (fun (entry : entry) ->
      match entry.id with
      | Some id -> Hashtbl.replace table id entry
      | None -> ())
    entries;
  table

let validate_parent_graph entries =
  let by_id = entry_table entries in
  let finished = Hashtbl.create 64 in
  let visiting = Hashtbl.create 64 in
  let rec visit (entry : entry) =
    match entry.id with
    | None -> Error "version 2 or 3 entry has no id"
    | Some id when Hashtbl.mem finished id -> Ok ()
    | Some id when Hashtbl.mem visiting id ->
        Error (Printf.sprintf "entry parent cycle at %s" id)
    | Some id ->
        Hashtbl.add visiting id ();
        Fun.protect
          ~finally:(fun () -> Hashtbl.remove visiting id)
          (fun () ->
            match entry.parent_id with
            | None ->
                Hashtbl.add finished id ();
                Ok ()
            | Some parent -> (
                match Hashtbl.find_opt by_id parent with
                | None ->
                    Error (Printf.sprintf "missing parent entry %s" parent)
                | Some parent_entry ->
                    let* () = visit parent_entry in
                    Hashtbl.add finished id ();
                    Ok ()))
  in
  let rec loop = function
    | [] -> Ok ()
    | entry :: rest ->
        let* () = visit entry in
        loop rest
  in
  loop entries

let validate_references entries =
  let ids = Hashtbl.create 64 in
  List.iter
    (fun (entry : entry) ->
      match entry.id with
      | Some id -> Hashtbl.add ids id ()
      | None -> ())
    entries;
  let target_exists target = Hashtbl.mem ids target in
  let rec loop = function
    | [] -> Ok ()
    | (entry : entry) :: rest -> (
      let* reference = reference_of_entry entry in
      match reference with
      | None -> loop rest
      | Some reference ->
        let target = reference_target reference in
        if target = "" &&
           (match reference with Compaction_reference _ -> true | _ -> false)
        then loop rest
        else if target = "" then
          Error
            (Printf.sprintf "%s reference has an empty target"
               (reference_label reference))
        else if not (target_exists target) then
          Error
            (Printf.sprintf "%s reference %s does not name a source entry"
               (reference_label reference) target)
        else loop rest)
  in
  loop entries

let parse_values ?(hidden_unicode = Hidden_unicode.empty) values =
  match values with
  | [] -> Error "session has no header"
  | header_value :: rest -> (
    match parse_header header_value with
    | Error error -> Error error
    | Ok header ->
      let seen = Hashtbl.create 64 in
      Hashtbl.add seen header.id ();
      let rec loop acc = function
        | [] ->
          let session = { header; entries = List.rev acc; hidden_unicode } in
          if header.version = 1 then Ok session
          else
            let* () = validate_parent_graph session.entries in
            let* () = validate_references session.entries in
            Ok session
        | value :: remaining -> (
          match parse_entry value with
          | Error error -> Error error
          | Ok entry -> (
            match entry.id with
            | None when header.version >= 2 ->
              Error (Printf.sprintf "JSONL line %d has no entry id" value.line)
            | Some id when Hashtbl.mem seen id ->
              Error (Printf.sprintf "duplicate entry id %s" id)
            | Some id ->
                Hashtbl.add seen id ();
                loop (entry :: acc) remaining
            | None -> loop (entry :: acc) remaining))
      in
      loop [] rest)

let read_file path =
  match Jsonl.parse_file_with_report path with
  | Error error -> Error error
  | Ok (values, report) -> parse_values ~hidden_unicode:report values

let read_header path =
  match Jsonl.parse_first path with
  | Error error -> Error error
  | Ok None -> Error "session has no header"
  | Ok (Some value) -> parse_header value

let walk by_id entry acc =
  let seen = Hashtbl.create 64 in
  let rec loop entry acc =
    match entry.id with
    | None -> Error "cannot walk an entry without an id"
    | Some id when Hashtbl.mem seen id ->
        Error (Printf.sprintf "entry parent cycle at %s" id)
    | Some id ->
        Hashtbl.add seen id ();
        Fun.protect
          ~finally:(fun () -> Hashtbl.remove seen id)
          (fun () ->
            let acc = entry :: acc in
            match entry.parent_id with
            | None -> Ok acc
            | Some parent -> (
                match Hashtbl.find_opt by_id parent with
                | Some parent_entry -> loop parent_entry acc
                | None ->
                    Error (Printf.sprintf "missing parent entry %s" parent)))
  in
  loop entry acc

let json (entry : entry) = entry.raw.json

let rollback_target entry =
  if entry.kind <> "custom" then Ok None
  else
    match Util.field "customType" (json entry) with
    | Some (`String "boilerplate.rollback") -> (
      match Util.field "data" (json entry) with
      | Some (`Assoc data) -> (
        match List.assoc_opt "targetId" data with
        | Some (`String target) -> Ok (Some target)
        | _ -> Error "rollback entry has no targetId")
      | _ -> Error "rollback entry has no data object")
    | _ -> Ok None

let active_path session =
  let is_usage (entry : entry) = entry.kind = "usage" in
  if session.header.version = 1 then
    Ok (List.filter (fun entry -> not (is_usage entry)) session.entries)
  else
    let by_id = entry_table session.entries in
    let rec choose_leaf state = function
      | [] -> Ok (fst state)
      | entry :: rest when is_usage entry -> choose_leaf state rest
      | entry :: rest -> (
        match rollback_target entry with
        | Error error -> Error error
        | Ok (Some target) -> (
          match Hashtbl.find_opt by_id target with
          | Some target_entry -> choose_leaf (Some target_entry, true) rest
          | None -> Error (Printf.sprintf "rollback target %s not found" target))
        | Ok None ->
          let current, rollback_active = state in
          let next =
            match current, rollback_active with
            | Some leaf, true when entry.parent_id = leaf.id -> (Some entry, true)
            | Some _, true -> state
            | _ -> (
              match entry.id with
              | Some _ -> (Some entry, false)
              | None -> state)
          in
          choose_leaf next rest)
    in
    let* leaf = choose_leaf (None, false) session.entries in
    match leaf with
    | None -> Ok []
    | Some entry ->
      let* path = walk by_id entry [] in
      Ok (List.filter (fun entry -> not (is_usage entry)) path)

let message_role entry =
  if entry.kind <> "message" then None
  else
    match Util.field "message" (json entry) with
    | Some message -> (
      match Util.field "role" message with
      | Some (`String role) -> Some role
      | _ -> None)
    | None -> None

let is_system_message entry = message_role entry = Some "system"

let normalize_name text =
  let buffer = Buffer.create (String.length text) in
  let pending_space = ref false in
  String.iter
    (fun character ->
      match character with
      | ' ' | '\t' | '\n' | '\r' ->
        if Buffer.length buffer > 0 then pending_space := true
      | character ->
        if !pending_space then Buffer.add_char buffer ' ';
        pending_space := false;
        Buffer.add_char buffer character)
    text;
  Buffer.contents buffer |> String.trim

let clip_utf8 ~max_bytes text =
  if String.length text <= max_bytes then text
  else
    let rec boundary index =
      if index <= 0 then 0
      else if Char.code text.[index] land 0xc0 = 0x80 then boundary (index - 1)
      else index
    in
    String.sub text 0 (boundary max_bytes) ^ "..."

let session_info_name entry =
  if entry.kind <> "session_info" then None
  else
    match Util.string_field "name" (json entry) with
    | Some name -> Some (normalize_name name)
    | None -> None

let explicit_name_from_path path =
  List.fold_left
    (fun current entry ->
      match session_info_name entry with
      | Some name -> Some name
      | None -> current)
    None path

let explicit_name session =
  let* path = active_path session in
  Ok (explicit_name_from_path path)

let first_user_name_from_path path =
  let rec loop = function
    | [] -> None
    | entry :: rest ->
      if message_role entry <> Some "user" then loop rest
      else
        match Util.field "message" (json entry) with
        | None -> loop rest
        | Some message -> (
          match Content.answer_text message with
          | Error _ -> loop rest
          | Ok text ->
            let name = normalize_name text in
            if name = "" then loop rest
            else Some (clip_utf8 ~max_bytes:80 name))
  in
  loop path

let display_name session =
  let* path = active_path session in
  match explicit_name_from_path path with
  | Some name when name <> "" -> Ok (Some name)
  | _ -> Ok (first_user_name_from_path path)

let compaction_first_kept entry =
  if entry.kind <> "compaction" then Ok None
  else
    match Util.field "firstKeptEntryId" (json entry) with
    | Some (`String id) -> Ok (Some id)
    | _ -> Error "compaction entry has no firstKeptEntryId"

let rec drop count entries =
  if count <= 0 then entries
  else
    match entries with
    | [] -> []
    | _ :: rest -> drop (count - 1) rest

let rec take count entries =
  if count <= 0 then []
  else
    match entries with
    | [] -> []
    | entry :: rest -> entry :: take (count - 1) rest

let rec find_index target index = function
  | [] -> None
  | entry :: _ when entry.id = Some target -> Some index
  | _ :: rest -> find_index target (index + 1) rest

let rec find_last_compaction index current = function
  | [] -> Ok current
  | entry :: rest -> (
    match compaction_first_kept entry with
    | Error error -> Error error
    | Ok None -> find_last_compaction (index + 1) current rest
    | Ok (Some first_kept) ->
      find_last_compaction (index + 1) (Some (index, entry, first_kept)) rest)

let replace_field name value json =
  match json with
  | `Assoc fields ->
    let rec replace = function
      | [] -> [name, value]
      | (key, _) :: rest when key = name -> (key, value) :: rest
      | field :: rest -> field :: replace rest
    in
    `Assoc (replace fields)
  | _ -> json

let remove_field name json =
  match json with
  | `Assoc fields ->
    `Assoc (List.filter (fun (key, _) -> key <> name) fields)
  | _ -> json

let apply_replacement (entry : entry) replacement =
  if entry.kind <> "message" && entry.kind <> "custom_message" then
    Error "context_edit target kind is not supported"
  else
    match replacement with
  | `Null -> Ok None
  | `Assoc fields -> (
    match List.assoc_opt "content" fields with
    | None -> Error "context_edit replacement has no content"
    | Some content ->
      let content =
        if message_role entry = Some "assistant" || message_role entry = Some "toolResult" then
          match content with
          | `String text ->
            `List [`Assoc ["type", `String "text"; "text", `String text]]
          | _ -> content
        else content
      in
      let* updated =
        if entry.kind = "message" then (
          match Util.field "message" (json entry) with
          | Some message ->
            Ok
              (replace_field "message"
                 (remove_field "reasoning"
                    (remove_field "reasoning_content"
                       (replace_field "content" content message)))
                 (json entry))
          | None -> Error "message entry has no message object")
        else if entry.kind = "custom_message" then
          Ok (replace_field "content" content (json entry))
        else Error "context_edit target kind is not supported"
      in
      Ok (Some { entry with raw = { entry.raw with json = updated } }))
  | _ -> Error "context_edit replacement must be an object or null"

let rec collect_edits seen acc = function
  | [] -> Ok acc
  | entry :: rest when entry.kind = "context_edit" -> (
    match Util.string_field "targetId" (json entry) with
    | None -> Error "context_edit entry has no targetId"
    | Some target ->
      if not (List.mem target seen) then
        Error "context_edit target does not precede the edit"
      else (
        match Util.field "replacement" (json entry) with
        | None -> Error "context_edit entry has no replacement"
        | Some replacement ->
          let seen = match entry.id with Some id -> id :: seen | None -> seen in
          collect_edits seen ((target, replacement) :: acc) rest))
  | entry :: rest ->
    let seen = match entry.id with Some id -> id :: seen | None -> seen in
    collect_edits seen acc rest

let rec apply_edits acc entries edits =
  match entries with
  | [] -> Ok (List.rev acc)
  | entry :: rest -> (
    match entry.id with
    | Some id -> (
      match List.assoc_opt id edits with
      | None -> apply_edits (entry :: acc) rest edits
      | Some replacement -> (
        match apply_replacement entry replacement with
        | Error error -> Error error
        | Ok None -> apply_edits acc rest edits
        | Ok (Some updated) -> apply_edits (updated :: acc) rest edits))
    | None -> apply_edits (entry :: acc) rest edits)

let selected_context path =
  let* last = find_last_compaction 0 None path in
  match last with
  | None -> Ok path
  | Some (index, compaction, first_kept) ->
    let after = drop (index + 1) path in
    if first_kept = "" || compaction.id = Some first_kept then
      Ok (compaction :: after)
    else
      let* start =
        match find_index first_kept 0 path with
        | Some start when start < index -> Ok start
        | _ -> Error "compaction firstKeptEntryId is not before the compaction"
      in
      let retained =
        take (index - start) (drop start path)
        |> List.filter (fun entry -> not (is_system_message entry))
      in
      Ok (compaction :: retained @ after)

let rec validate_edit_targets path = function
  | [] -> Ok ()
  | (target, _) :: rest ->
    if List.exists (fun entry -> entry.id = Some target) path then
      validate_edit_targets path rest
    else Error (Printf.sprintf "context_edit target %s does not exist" target)

let context_entries session =
  let* path = active_path session in
  let* selected = selected_context path in
  let* edits = collect_edits [] [] selected in
  let* () = validate_edit_targets selected edits in
  apply_edits [] selected edits

let path_to session id =
  if session.header.version = 1 then
    let rec prefix acc = function
      | [] -> Error (Printf.sprintf "entry %s not found" id)
      | entry :: _ when entry.id = Some id -> Ok (List.rev (entry :: acc))
      | entry :: rest -> prefix (entry :: acc) rest
    in
    prefix [] session.entries
  else
    let by_id = entry_table session.entries in
    match Hashtbl.find_opt by_id id with
    | Some entry -> walk by_id entry []
    | None -> Error (Printf.sprintf "entry %s not found" id)

let raw_line (entry : entry) = entry.raw.raw
let header_id session = session.header.id
let cwd session = session.header.cwd
let network session = session.header.network
let header_version session = session.header.version
let subagent session = session.header.subagent
let subagent_config session = session.header.subagent_config

let header_json ~id ~cwd ~timestamp ?parent_session ?project_dir
    ?project_read_only ?network ?subagent ?subagent_config () =
  let parent =
    match parent_session with
    | None -> []
    | Some path -> ["parentSession", `String path]
  in
  let project =
    match project_dir with
    | None -> []
    | Some directory ->
      ["projectDir", `String directory;
       "projectReadOnly", `Bool (Option.value project_read_only ~default:false)]
  in
  let network =
    match network with
    | None -> []
    | Some mode -> ["network", `String mode]
  in
  let subagent =
    match subagent, subagent_config with
    | None, None -> []
    | None, Some _ ->
      invalid_arg "Session.header_json: subagent configuration requires a marker"
    | Some { parent_id; depth }, config ->
      let config_fields =
        match config with
        | None -> []
        | Some { agent; allowed_tools; profile; thinking } ->
          let string_or_null = function
            | Some value -> `String value
            | None -> `Null
          in
          ["agent", string_or_null agent;
           "allowed_tools",
           (match allowed_tools with
            | Some tools -> `List (List.map (fun name -> `String name) tools)
            | None -> `Null);
           "profile", string_or_null profile;
           "thinking", string_or_null thinking]
      in
      ["subagent",
       `Assoc
         (["parentId", `String parent_id; "depth", `Int depth] @ config_fields)]
  in
  `Assoc
    (["type", `String "session"; "version", `Int 3; "id", `String id;
      "timestamp", `String timestamp; "cwd", `String cwd]
     @ project @ network @ parent @ subagent)

let message_content_json_with_thinking ~thinking ~id ~parent_id ~timestamp ~role
    ~content ~message_timestamp =
  let thinking_fields =
    match thinking with
    | Some thinking when role = "assistant" && thinking <> "" ->
      ["reasoning_content", `String thinking]
    | _ -> []
  in
  `Assoc
    ["type", `String "message"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp;
     "message", `Assoc (["role", `String role; "content", content;
                         "timestamp", `Int message_timestamp] @ thinking_fields)]

let message_json_with_thinking ~thinking ~id ~parent_id ~timestamp ~role ~text
    ~message_timestamp =
  let content =
    if role = "assistant" then
      `List [`Assoc ["type", `String "text"; "text", `String text]]
    else `String text
  in
  message_content_json_with_thinking ~thinking ~id ~parent_id ~timestamp ~role
    ~content ~message_timestamp

let message_content_json ~id ~parent_id ~timestamp ~role ~content ~message_timestamp =
  message_content_json_with_thinking ~thinking:None ~id ~parent_id ~timestamp ~role
    ~content ~message_timestamp

let message_json ~id ~parent_id ~timestamp ~role ~text ~message_timestamp =
  message_json_with_thinking ~thinking:None ~id ~parent_id ~timestamp ~role ~text
    ~message_timestamp

let compaction_json ~id ~parent_id ~timestamp ~summary ~first_kept_entry_id =
  `Assoc
    ["type", `String "compaction"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "summary", `String summary;
     "firstKeptEntryId", `String first_kept_entry_id]

let rollback_json ~id ~parent_id ~timestamp ~target_id =
  `Assoc
    ["type", `String "custom"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "customType", `String "boilerplate.rollback";
     "data", `Assoc ["targetId", `String target_id]]

let context_edit_json ~id ~parent_id ~timestamp ~target_id ~replacement =
  `Assoc
    ["type", `String "context_edit"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "targetId", `String target_id;
     "replacement", replacement]

let session_info_json ~id ~parent_id ~timestamp ~name =
  `Assoc
    ["type", `String "session_info"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "name", `String name]

let branch_summary_json ~id ~parent_id ~timestamp ~summary =
  `Assoc
    ["type", `String "branch_summary"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "summary", `String summary]

let custom_message_json ~id ~parent_id ~timestamp ~content =
  `Assoc
    ["type", `String "custom_message"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "content", content]

let todo_json ~id ~parent_id ~timestamp ~todo_id ~text ~status ~sequence =
  `Assoc
    ["type", `String "todo"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "todoId", `String todo_id;
     "text", `String text; "status", `String status;
     "sequence", `Int sequence]

let usage_json ~id ~parent_id ~timestamp ~model_calls ~usage =
  `Assoc
    ["type", `String "usage"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp; "modelCalls", `Int model_calls;
     "usage", usage]

let usage_json_with_metadata ~metadata ~id ~parent_id ~timestamp ~model_calls ~usage =
  match usage_json ~id ~parent_id ~timestamp ~model_calls ~usage with
  | `Assoc fields ->
    `Assoc (fields @ ["model", Model_profile.metadata_to_json metadata])
  | json -> json

let tool_call_message_json_with_thinking ~thinking ~id ~parent_id ~timestamp ~text
    ~calls ~message_timestamp =
  let text_blocks =
    if text = "" then []
    else [`Assoc ["type", `String "text"; "text", `String text]]
  in
  let call_blocks =
    List.map
      (fun (call_id, name, arguments) ->
        `Assoc
          ["type", `String "toolCall"; "id", `String call_id; "name", `String name;
           "arguments", arguments])
      calls
  in
  `Assoc
    ["type", `String "message"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp;
     "message",
     `Assoc
       (["role", `String "assistant";
         "content", `List (text_blocks @ call_blocks);
         "timestamp", `Int message_timestamp]
        @ (match thinking with
           | Some thinking when thinking <> "" ->
             ["reasoning_content", `String thinking]
           | _ -> []))]

let tool_call_message_json ~id ~parent_id ~timestamp ~text ~calls ~message_timestamp =
  tool_call_message_json_with_thinking ~thinking:None ~id ~parent_id ~timestamp ~text
    ~calls ~message_timestamp

let tool_result_json ~id ~parent_id ~timestamp ~tool_call_id ~tool_name ~text ~is_error
    ~message_timestamp ~details =
  let details_fields =
    match details with
    | Some details -> ["details", details]
    | None -> []
  in
  `Assoc
    ["type", `String "message"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String timestamp;
     "message",
     `Assoc
       (["role", `String "toolResult"; "toolCallId", `String tool_call_id;
         "toolName", `String tool_name;
         "content", `List [`Assoc ["type", `String "text"; "text", `String text]];
         "isError", `Bool is_error; "timestamp", `Int message_timestamp]
        @ details_fields)]
