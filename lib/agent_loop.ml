let ( let* ) = Result.bind

type tool_capability = {
  schemas : Yojson.Basic.t list;
  execute_detailed :
    store:Store.capability ->
    provider_model:string -> models_path:string -> session_dir:string -> id:string ->
    call:Model.tool_call ->
    (Tool.output * Yojson.Basic.t option, string) result;
  output_text : Tool.output -> string;
}

type detailed_run = {
  reply : string option;
  tool_results : (string * string * Yojson.Basic.t option) list;
  error : string option;
  usage : Model.usage;
  model_calls : int;
}

type context_compacted = {
  entry_id : string;
  keep_user_turns : int;
  before_messages : int;
  after_messages : int;
}

type queue_drain =
  include_follow_up:bool ->
  final_turn:bool ->
  append:(Yojson.Basic.t -> (unit, string) result) ->
  unit -> (bool, string) result

let no_queue_drain ~include_follow_up:_ ~final_turn:_ ~append:_ () = Ok false

type auto_compact_settings = {
  enabled : bool;
  percent : int;
  keep_user_turns : int;
  max_tokens : int;
}

let env_boolean name default =
  match Sys.getenv_opt name with
  | None | Some "" -> Ok default
  | Some value -> (
    match String.lowercase_ascii value with
    | "true" | "1" -> Ok true
    | "false" | "0" -> Ok false
    | _ -> Error (name ^ " must be true or false"))

let env_integer name default validate expectation =
  match Sys.getenv_opt name with
  | None | Some "" -> Ok default
  | Some value -> (
    match int_of_string_opt value with
    | Some number when validate number -> Ok number
    | _ -> Error (name ^ " must be " ^ expectation))

let auto_compact_settings () =
  let* enabled = env_boolean "BOILERPLATE_AUTO_COMPACT" true in
  let* percent =
    env_integer "BOILERPLATE_AUTO_COMPACT_PERCENT" 85
      (fun value -> value >= 1 && value <= 99) "an integer between 1 and 99"
  in
  let* keep_user_turns =
    env_integer "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS" 1
      (fun value -> value >= 0) "a non-negative integer"
  in
  let* max_tokens =
    env_integer "BOILERPLATE_AUTO_COMPACT_MAX_TOKENS" 0
      (fun value -> value >= 0) "a non-negative integer"
  in
  Ok { enabled; percent; keep_user_turns; max_tokens }

type tool_recovery_settings = {
  output_limit_retries : int;
  max_identical_tool_failures : int;
}

let tool_recovery_settings () =
  let* output_limit_retries =
    env_integer "BOILERPLATE_OUTPUT_LIMIT_RETRIES" 6
      (fun value -> value >= 0) "a non-negative integer"
  in
  let* max_identical_tool_failures =
    env_integer "BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES" 0
      (fun value -> value >= 0) "a non-negative integer"
  in
  Ok { output_limit_retries; max_identical_tool_failures }

let max_estimate_chars = 16_777_216

let bounded_add a b =
  if a >= max_estimate_chars || b >= max_estimate_chars - a then
    max_estimate_chars
  else a + b

let json_length json = String.length (Yojson.Basic.to_string json)

let details_estimate_chars details =
  match details with
  | `Assoc fields ->
      let has_replay_summary =
        List.exists (fun (name, _) -> name = "replaySummary") fields
      in
      let fields =
        List.filter (fun (name, _) -> name <> "replaySummary") fields
      in
      if has_replay_summary && fields = [] then 0
      else json_length (`Assoc fields)
  | _ -> json_length details

let tool_call_identity_chars calls =
  List.fold_left
    (fun total call ->
      let id =
        match Util.string_field "id" call with
        | Some value -> String.length value
        | None -> 0
      in
      let name =
        match Util.string_field "name" call with
        | Some value -> String.length value
        | None -> 0
      in
      bounded_add total (id + name))
    0 calls

let message_estimate_chars (message : Context.message) =
  let details =
    match message.Context.details with
    | None -> 0
    | Some details -> details_estimate_chars details
  in
  let tool_call_id =
    match message.Context.tool_call_id with
    | None -> 0
    | Some id -> String.length id
  in
  let tool_name =
    match message.Context.tool_name with
    | None -> 0
    | Some name -> String.length name
  in
  let tool_calls = tool_call_identity_chars message.Context.tool_calls in
  min max_estimate_chars
    (bounded_add
       (json_length (Content.estimation_content message.Context.content))
       (bounded_add details
          (bounded_add tool_calls (tool_call_id + tool_name))))

(* JSON encoding overhead is included deliberately. The estimate is bounded so
   a corrupt or very large context cannot overflow the token arithmetic. *)
let estimate_tokens messages =
  let chars =
    List.fold_left
      (fun total message -> bounded_add total (message_estimate_chars message))
      0 messages
  in
  (chars + 3) / 4

let prompt_tokens_value json =
  match Util.field "promptTokens" json with
  | Some (`Int value) when value >= 0 -> Some value
  | _ -> (
    match Util.field "prompt_tokens" json with
    | Some (`Int value) when value >= 0 -> Some value
    | _ -> (
      match Util.field "input_tokens" json with
      | Some (`Int value) when value >= 0 -> Some value
      | _ -> None))

let last_prompt_tokens_from_session session =
  let rec loop = function
    | [] -> None
    | entry :: rest when entry.Session.kind <> "usage" -> loop rest
    | entry :: _ ->
      let json = Session.json entry in
      (match Util.field "modelCalls" json with
       | Some (`Int calls) when calls <> 1 -> None
       | _ -> (
         match Util.field "usage" json with
         | Some usage -> prompt_tokens_value usage
         | None -> None))
  in
  loop (List.rev session.Session.entries)

let max_summary_argument_chars = 60

let rec safe_summary_cut text index =
  if index <= 0 then 0
  else
    let code = Char.code text.[index] in
    if code land 0xc0 = 0x80 then safe_summary_cut text (index - 1)
    else index

let summary_argument value =
  let value =
    if String.length value > max_summary_argument_chars then
      String.sub value 0 (safe_summary_cut value max_summary_argument_chars) ^ "..."
    else value
  in
  let buffer = Buffer.create (String.length value + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (fun character ->
      match character with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | character ->
        let code = Char.code character in
        if code < 32 || code = 127 then
          Buffer.add_string buffer (Printf.sprintf "\\x%02X" code)
        else Buffer.add_char buffer character)
    value;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let compact_summary_field field =
  if String.length field > 0 && field.[0] = '"' then field
  else
    match String.index_opt field '=' with
    | Some index
      when index > 0 && index + 1 < String.length field
           && field.[index + 1] = '"' ->
      String.sub field (index + 1) (String.length field - index - 1)
    | _ -> field

let timeout_capable_tool = function
  | "shell" | "read_file" | "write_file" | "search_files" | "subagent" -> true
  | _ -> false

let format_elapsed seconds =
  let seconds = max 0.0 seconds in
  let total_seconds = int_of_float (floor (seconds +. 0.5)) in
  if seconds < 60.0 then Printf.sprintf "%ds" total_seconds
  else if seconds < 3600.0 then
    Printf.sprintf "%dm%ds" (total_seconds / 60) (total_seconds mod 60)
  else
    Printf.sprintf "%dh%dm%ds" (total_seconds / 3600)
      ((total_seconds mod 3600) / 60) (total_seconds mod 60)

let summary_status ?elapsed_seconds output =
  match output.Tool.exit_code, elapsed_seconds with
  | 0, None -> "(ok)"
  | 0, Some elapsed_seconds -> "(ok " ^ format_elapsed elapsed_seconds ^ ")"
  | exit_code, None -> Printf.sprintf "(exit %d)" exit_code
  | exit_code, Some elapsed_seconds ->
      Printf.sprintf "(exit %d %s)" exit_code (format_elapsed elapsed_seconds)

let string_list values =
  let rec loop acc = function
    | [] -> Some (List.rev acc)
    | `String value :: rest -> loop (value :: acc) rest
    | _ -> None
  in
  loop [] values

let array_string value =
  try
    match Yojson.Basic.from_string value with
    | `List values -> string_list values
    | _ -> None
  with Yojson.Json_error _ -> None

let array_field name arguments =
  match Util.field name arguments with
  | Some (`List values) -> string_list values
  | Some (`String value) -> array_string value
  | _ -> None

let collection_or_single collection_name single_name arguments =
  match Util.field collection_name arguments with
  | Some _ -> (
    match array_field collection_name arguments with
    | Some values -> Some (values, true)
    | None -> None)
  | None -> (
    match Util.string_field single_name arguments with
    | Some value ->
      let trimmed = String.trim value in
      if String.length trimmed > 0 && trimmed.[0] = '[' then (
        match array_string value with
        | Some values -> Some (values, true)
        | None -> Some ([value], false))
      else Some ([value], false)
    | None -> None)

let collection_fields singular_name plural_name values multiple =
  match values with
  | [] -> [plural_name ^ "=0"]
  | first :: _ ->
    let fields = [singular_name ^ "=" ^ summary_argument first] in
    if multiple then fields @ [Printf.sprintf "%s=%d" plural_name (List.length values)]
    else fields

let replaced_occurrences path stdout =
  let prefix = "edited " ^ path ^ ": replaced " in
  let suffix = " occurrence(s)" in
  let rec digits_end text index =
    if index < String.length text
       && text.[index] >= '0' && text.[index] <= '9'
    then digits_end text (index + 1)
    else index
  in
  let rec find_line = function
    | [] -> None
    | line :: rest ->
      if String.starts_with ~prefix line then
        let start = String.length prefix in
        let finish = digits_end line start in
        if finish > start
           && String.length line - finish >= String.length suffix
           && String.sub line finish (String.length suffix) = suffix
        then int_of_string_opt (String.sub line start (finish - start))
        else find_line rest
      else find_line rest
  in
  find_line (String.split_on_char '\n' stdout)

let write_line_delta path stdout =
  let prefix = "wrote " ^ path ^ ": +" in
  let rec digits_end text index =
    if index < String.length text
       && text.[index] >= '0' && text.[index] <= '9'
    then digits_end text (index + 1)
    else index
  in
  let rec find_line = function
    | [] -> None
    | line :: rest ->
      if not (String.starts_with ~prefix line) then find_line rest
      else
        let start = String.length prefix in
        let added_end = digits_end line start in
        if added_end = start || added_end >= String.length line
           || line.[added_end] <> '/'
        then find_line rest
        else
          let removed_start = added_end + 1 in
          let removed_end = digits_end line removed_start in
          if removed_end = removed_start || removed_end <> String.length line then
            find_line rest
          else
            match
              int_of_string_opt
                (String.sub line start (added_end - start)),
              int_of_string_opt
                (String.sub line removed_start (removed_end - removed_start))
            with
            | Some added, Some removed -> Some (added, removed)
            | _ -> find_line rest
  in
  find_line (String.split_on_char '\n' stdout)

let valid_summary_tool_name name =
  name <> ""
  && String.length name <= 32
  && String.for_all
       (function
         | 'a' .. 'z' | '0' .. '9' | '_' -> true
         | _ -> false)
       name

let subagent_tools_summary arguments =
  match Util.field "tools" arguments with
  | None -> []
  | Some (`List values) -> (
    match string_list values with
    | Some names
      when List.length names <= 9 && List.for_all valid_summary_tool_name names ->
      if names = [] then ["tools=0"]
      else ["tools=" ^ String.concat "," names]
    | _ -> ["tools=invalid"])
  | Some _ -> ["tools=invalid"]

let subagent_selection_summary arguments =
  let selection name valid =
    match Util.field name arguments with
    | None -> []
    | Some (`String value) when valid value -> [name ^ "=" ^ value]
    | Some _ -> [name ^ "=invalid"]
  in
  selection "profile" Model_profile.valid_name
  @ selection "thinking" Model_profile.valid_thinking
  @ selection "agent" Model_profile.valid_name

let subagent_timeout_summary arguments =
  match Util.field "timeout_seconds" arguments with
  | None -> []
  | Some (`Int value) when value > 0 -> [Printf.sprintf "timeout=%ds" value]
  | Some _ -> ["timeout=invalid"]

let subagent_task_summary arguments =
  match Util.field "tasks" arguments with
  | Some (`List tasks)
    when List.for_all (function `String _ -> true | _ -> false) tasks -> (
      match string_list tasks with
      | Some (first :: _) -> ["task=" ^ summary_argument first]
      | _ -> [])
  | _ -> []

let subagent_message_summary arguments =
  match Util.string_field "message" arguments with
  | Some message when String.trim message <> "" ->
      ["message=" ^ summary_argument message]
  | _ -> []

let catalogue_entry_count text =
  let rec count lines total =
    match lines with
    | [] -> total
    | line :: rest ->
      let is_entry =
        String.length line >= 2 && line.[0] = '-' && line.[1] = ' '
      in
      count rest (if is_entry then total + 1 else total)
  in
  count (String.split_on_char '\n' text) 0

let catalogue_summary_count details output =
  let from_details =
    match details with
    | Some details -> (
      match Util.field "skillCount" details with
      | Some (`Int count) when count >= 0 -> Some count
      | _ -> None)
    | None -> None
  in
  match from_details with
  | Some count -> count
  | None -> catalogue_entry_count output.Tool.stdout

let output_line_count output =
  let lines =
    String.split_on_char '\n' output.Tool.stdout
    |> List.filter (fun line -> String.trim line <> "")
  in
  if List.exists
       (fun line ->
         String.starts_with ~prefix:"No matches found." line
         || String.starts_with ~prefix:"No sessions found." line)
       lines
  then 0
  else List.length lines

let int_summary_field name arguments =
  match Util.field name arguments with
  | Some (`Int value) -> Some value
  | _ -> None

let scratchpad_item_line line =
  let prefixes = ["- [ ] "; "- [x] "; "- [X] "] in
  List.exists
    (fun prefix ->
      String.starts_with ~prefix line
      &&
      let rest =
        String.sub line (String.length prefix)
          (String.length line - String.length prefix)
      in
      String.starts_with ~prefix:"<!-- scratchpad:" rest)
    prefixes

let scratchpad_list_count output =
  String.split_on_char '\n' output.Tool.stdout
  |> List.filter scratchpad_item_line |> List.length

let scratchpad_confirmation_id output prefix =
  match String.split_on_char '\n' output.Tool.stdout with
  | line :: _ when String.starts_with ~prefix line ->
    let id =
      String.sub line (String.length prefix)
        (String.length line - String.length prefix)
    in
    if id = "" then None else Some id
  | _ -> None

let subagent_output_status output =
  let words =
    String.split_on_char ' ' output.Tool.stdout
    |> List.concat_map (fun word -> String.split_on_char '\n' word)
    |> List.filter (fun word -> word <> "")
  in
  let rec find = function
    | [] -> None
    | word :: rest ->
      if String.starts_with ~prefix:"status=" word then Some word else find rest
  in
  find words

let process_output_summary output =
  try
    let json = Yojson.Basic.from_string output.Tool.stdout in
    let status =
      match Util.field "status" json with
      | Some (`String value)
        when List.mem value ["running"; "exited"; "timed_out"; "stopped"] ->
        ["status=" ^ value]
      | _ -> []
    in
    let stdout_bytes =
      match Util.field "stdout_bytes" json with
      | Some (`Int count) when count >= 0 ->
        [Printf.sprintf "stdout_bytes=%d" count]
      | _ -> []
    in
    status @ stdout_bytes
  with Yojson.Json_error _ -> []

let tool_summary ?output ?details ?elapsed_seconds (call : Model.tool_call) =
  let arguments = call.Model.arguments in
  let elapsed_seconds =
    if timeout_capable_tool call.Model.name then elapsed_seconds else None
  in
  let with_summary fields =
    let fields =
      match fields with
      | [field] -> [compact_summary_field field]
      | _ -> fields
    in
    let status =
      match output with
      | Some output -> [summary_status ?elapsed_seconds output]
      | None -> []
    in
    Some (String.concat " " (call.Model.name :: (fields @ status)))
  in
  let with_output fields output_fields =
    match output with
    | Some output -> fields @ output_fields output
    | None -> fields
  in
  let string_field name = Util.string_field name arguments in
  let memory_target_fields () =
    match string_field "target" with
    | Some target ->
      let fields = ["target=" ^ summary_argument target] in
      let fields =
        match string_field "path" with
        | Some path -> fields @ ["path=" ^ summary_argument path]
        | None -> fields
      in
      let fields =
        match string_field "date" with
        | Some date -> fields @ ["date=" ^ summary_argument date]
        | None -> fields
      in
      Some fields
    | None -> None
  in
  match call.Model.name with
  | "memory_read" -> (
    match string_field "target" with
    | Some target ->
      let fields = ["target=" ^ summary_argument target] in
      let fields =
        match string_field "date" with
        | Some date -> fields @ ["date=" ^ summary_argument date]
        | None -> fields
      in
      let fields =
        match string_field "path" with
        | Some path -> fields @ ["path=" ^ summary_argument path]
        | None -> fields
      in
      with_summary fields
    | None -> None)
  | "memory_write" -> (
    match string_field "target", string_field "content" with
    | Some target, Some content ->
      let fields = ["target=" ^ summary_argument target] in
      let fields =
        match string_field "path" with
        | Some path -> fields @ ["path=" ^ summary_argument path]
        | None -> fields
      in
      let fields =
        match string_field "date" with
        | Some date -> fields @ ["date=" ^ summary_argument date]
        | None -> fields
      in
      let mode =
        match string_field "mode" with Some mode -> mode | None -> "append"
      in
      with_summary
        (fields @ ["mode=" ^ summary_argument mode;
                   Printf.sprintf "bytes=%d" (String.length content)])
    | _ -> None)
  | "memory_edit" | "memory_forget" -> (
    match memory_target_fields () with
    | Some fields ->
      let fields =
        match Util.field "replaceAll" arguments with
        | Some (`Bool true) -> fields @ ["replaceAll=true"]
        | _ -> fields
      in
      with_summary fields
    | None -> None)
  | "memory_delete" -> (
    match memory_target_fields () with
    | Some fields ->
      let fields =
        match Util.field "confirm" arguments with
        | Some (`Bool value) ->
          fields @ [Printf.sprintf "confirm=%b" value]
        | _ -> fields
      in
      with_summary fields
    | None -> None)
  | "scratchpad" -> (
    match string_field "action" with
    | Some "list" ->
      with_summary
        (with_output ["action=\"list\""] (fun output ->
           [Printf.sprintf "count=%d" (scratchpad_list_count output)]))
    | Some "add" ->
      let id =
        match string_field "id" with
        | Some id -> Some id
        | None -> (
          match output with
          | Some output -> scratchpad_confirmation_id output "added "
          | None -> None)
      in
      let fields = ["action=\"add\""] in
      let fields =
        match id with
        | Some id -> fields @ ["id=" ^ summary_argument id]
        | None -> (
          match output with
          | Some _ -> fields @ ["id=unknown"]
          | None -> fields)
      in
      with_summary (fields @ ["count=1"])
    | Some "update" -> (
      match string_field "id" with
      | Some id ->
        with_summary
          ["action=\"update\""; "id=" ^ summary_argument id; "count=1"]
      | None -> None)
    | Some "remove" -> (
      match Util.field "ids" arguments with
      | Some (`List values) -> (
        match string_list values with
        | Some ids ->
          let id_fields =
            match ids with
            | [] -> []
            | id :: _ -> ["id=" ^ summary_argument id]
          in
          with_summary
            (["action=\"remove\""] @ id_fields
             @ [Printf.sprintf "ids=%d" (List.length ids);
                Printf.sprintf "count=%d" (List.length ids)])
        | None -> None)
      | Some _ -> None
      | None -> (
        match string_field "id" with
        | Some id ->
          with_summary
            ["action=\"remove\""; "id=" ^ summary_argument id; "count=1"]
        | None -> None))
    | Some _ | None -> None)
  | "memory_search" -> (
    match string_field "query" with
    | Some query ->
      let limit = match int_summary_field "limit" arguments with Some value -> value | None -> 5 in
      with_summary
        (with_output
           ["query=" ^ summary_argument query; Printf.sprintf "limit=%d" limit]
           (fun output ->
             [Printf.sprintf "results=%d" (output_line_count output)]))
    | None -> None)
  | "session_list" ->
    with_summary
      (with_output [] (fun output ->
         [Printf.sprintf "sessions=%d" (output_line_count output)]))
  | "session_search" -> (
    match string_field "query" with
    | Some query ->
      let limit = match int_summary_field "limit" arguments with Some value -> value | None -> 5 in
      with_summary
        (with_output
           ["query=" ^ summary_argument query; Printf.sprintf "limit=%d" limit]
           (fun output ->
             [Printf.sprintf "results=%d" (output_line_count output)]))
    | None -> None)
  | "session_read" -> (
    match string_field "id" with
    | Some id ->
      let fields = ["id=" ^ summary_argument id] in
      let fields =
        match int_summary_field "offset" arguments with
        | Some offset -> fields @ [Printf.sprintf "offset=%d" offset]
        | None -> fields
      in
      let fields =
        match int_summary_field "limit" arguments with
        | Some limit -> fields @ [Printf.sprintf "limit=%d" limit]
        | None -> fields
      in
      with_summary
        (with_output fields (fun output ->
           [Printf.sprintf "bytes=%d" (String.length output.Tool.stdout)]))
    | None -> None)
  | "compact_context" -> (
    let keep_user_turns =
      match call.Model.arguments with
      | `Assoc fields -> (
        match List.assoc_opt "keep_user_turns" fields with
        | None -> "1"
        | Some (`Int value) when value >= 0 -> string_of_int value
        | Some _ -> "invalid")
      | _ -> "invalid"
    in
    with_summary ["keep_user_turns=" ^ keep_user_turns])
  | "process" -> (
    match string_field "action", string_field "id" with
    | Some action, Some id
      when List.mem action ["status"; "output"; "stop"] && id <> "" ->
      with_summary
        (with_output
           ["action=" ^ summary_argument action; "id=" ^ summary_argument id]
           process_output_summary)
    | _ -> None)
  | "state" -> with_summary []
  | "shell" -> (
    match string_field "command" with
    | Some command -> with_summary ["command=" ^ summary_argument command]
    | None -> None)
  | "read_file" -> (
    match string_field "path" with
    | Some path ->
      let fields = [summary_argument path] in
      let fields =
        with_output fields (fun output ->
          [Printf.sprintf "bytes=%d" (String.length output.Tool.stdout)])
      in
      let fields =
        match output with
        | Some output when output.Tool.truncated -> fields @ ["truncated=true"]
        | _ -> fields
      in
      with_summary fields
    | None -> None)
  | "view_image" -> (
    match string_field "path" with
    | Some path -> with_summary ["path=" ^ summary_argument path]
    | None -> None)
  | "write_file" -> (
    match string_field "path", string_field "content" with
    | Some path, Some content ->
      let fields =
        [summary_argument path;
         Printf.sprintf "bytes=%d" (String.length content)]
      in
      let fields =
        match output with
        | Some output -> (
          match write_line_delta path output.Tool.stdout with
          | Some (added, removed) ->
            fields @ [Printf.sprintf "+%d/-%d" added removed]
          | None -> fields)
        | None -> fields
      in
      with_summary fields
    | _ -> None)
  | "edit_file" -> (
    match string_field "path" with
    | Some path when path <> "" ->
      let replace_all =
        match Util.field "replaceAll" arguments with
        | Some (`Bool value) -> value
        | None -> (
          match Util.field "replace_all" arguments with
          | Some (`Bool value) -> value
          | _ -> false)
        | _ -> false
      in
      let lint =
        match string_field "lint" with
        | Some lint when lint <> "" -> Some lint
        | _ -> None
      in
      let aliased_string_field name alias =
        match Util.field name arguments with
        | Some (`String value) -> Some value
        | Some _ -> None
        | None -> Util.string_field alias arguments
      in
      let old_text = aliased_string_field "oldText" "old_string" in
      let new_text = aliased_string_field "newText" "new_string" in
      let output_fields =
        match output with
        | Some output -> (
          match replaced_occurrences path output.Tool.stdout, old_text, new_text with
          | Some count, Some old_text, Some new_text ->
            [Printf.sprintf "+%d/-%d" (Util.line_count new_text * count)
               (Util.line_count old_text * count)]
          | _ -> [])
        | None -> []
      in
      let fields =
        [summary_argument path]
        @ (if replace_all then ["replaceAll=true"] else [])
        @ (match lint with
           | Some lint -> ["lint=" ^ summary_argument lint]
           | None -> [])
        @ output_fields
      in
      with_summary fields
    | _ -> None)
  | "search_files" -> (
    match string_field "pattern" with
    | Some pattern ->
      let path =
        match string_field "path" with Some path -> path | None -> "."
      in
      with_summary
        ["pattern=" ^ summary_argument pattern; "path=" ^ summary_argument path]
    | None -> None)
  | "web_search" -> (
    match collection_or_single "queries" "query" arguments with
    | Some (values, multiple) ->
      with_summary (collection_fields "query" "queries" values multiple)
    | None -> None)
  | "fetch_content" -> (
    match Util.field "responseId" arguments with
    | Some (`String id) -> with_summary ["responseId=" ^ summary_argument id]
    | Some _ -> None
    | None -> (
      match collection_or_single "urls" "url" arguments with
      | Some (values, multiple) ->
        with_summary (collection_fields "url" "urls" values multiple)
      | None -> None))
  | "skill_list" ->
    with_summary
      (with_output [] (fun output ->
         [Printf.sprintf "count=%d" (catalogue_summary_count details output)]))
  | "skill_read" -> (
    match string_field "name" with
    | Some name -> (
      match Util.field "path" arguments with
      | None -> with_summary [summary_argument (name ^ ":SKILL.md")]
      | Some (`String path) ->
        with_summary [summary_argument (name ^ ":" ^ path)]
      | Some _ -> None)
    | None -> None)
  | "subagent" -> (
    let legacy extra =
      match Util.field "tasks" arguments with
      | Some (`List tasks) ->
        if List.for_all (function `String _ -> true | _ -> false) tasks then
          with_summary
            ((Printf.sprintf "tasks=%d" (List.length tasks)
              :: subagent_task_summary arguments)
             @ extra @ subagent_tools_summary arguments
             @ subagent_timeout_summary arguments
             @ Subagent_depth.summary_fields ()
             @ subagent_selection_summary arguments)
        else None
      | _ -> None
    in
    match Util.string_field "action" arguments with
    | None -> legacy []
    | Some "run" -> legacy ["action=\"run\""]
    | Some action
      when List.mem action ["start"; "resume"; "status"; "steer"; "cancel"] ->
      let fields = ["action=" ^ summary_argument action] in
      let fields =
        match string_field "id" with
        | Some id -> fields @ ["id=" ^ summary_argument id]
        | None -> fields
      in
      let fields =
        if action = "steer" then fields @ subagent_message_summary arguments
        else fields
      in
      let fields =
        match output with
        | Some output -> (
          match subagent_output_status output with
          | Some status -> fields @ [status]
          | None -> fields)
        | None -> fields
      in
      let fields =
        match Util.field "tasks" arguments with
        | Some (`List tasks)
          when List.for_all (function `String _ -> true | _ -> false) tasks ->
          fields @ [Printf.sprintf "tasks=%d" (List.length tasks)]
          @ subagent_task_summary arguments
        | _ -> fields
      in
      let fields =
        if action = "start" || action = "resume" then
          fields @ subagent_tools_summary arguments
          @ subagent_timeout_summary arguments
          @ Subagent_depth.summary_fields ()
          @ subagent_selection_summary arguments
        else fields
      in
      with_summary fields
    | Some _ -> None)
  | "todo" -> (
    match string_field "action" with
    | Some "list" ->
      with_summary
        (with_output ["action=\"list\""] (fun output ->
           [Printf.sprintf "items=%d" (output_line_count output)]))
    | Some "add" -> (
      let text = string_field "text" in
      let id =
        match string_field "id" with
        | Some id -> Some id
        | None -> (
          match output with
          | Some output ->
            let stdout = output.Tool.stdout in
            let prefix = "added " in
            let plen = String.length prefix in
            if String.length stdout > plen
               && String.sub stdout 0 plen = prefix
            then
              let rest = String.sub stdout plen (String.length stdout - plen) in
              let id_len =
                match String.index_opt rest '\n' with
                | Some idx -> idx
                | None -> String.length rest
              in
              Some (String.sub rest 0 id_len)
            else None
          | None -> None)
      in
      let fields =
        match text with
        | Some t -> ["action=\"add\""; "text=" ^ summary_argument t]
        | None -> ["action=\"add\""]
      in
      let fields =
        match id with
        | Some id -> fields @ ["id=" ^ summary_argument id]
        | None -> fields
      in
      with_summary fields)
    | Some "update" -> (
      match string_field "id" with
      | Some id ->
        let fields =
          ["action=\"update\""; "id=" ^ summary_argument id]
        in
        let fields =
          match string_field "status" with
          | Some s -> fields @ ["status=" ^ summary_argument s]
          | None -> fields
        in
        let fields =
          match Util.field "done" arguments with
          | Some (`Bool true) -> fields @ ["done=true"]
          | Some (`Bool false) -> fields @ ["done=false"]
          | _ -> fields
        in
        with_summary fields
      | None -> None)
    | Some "remove" -> (
      match Util.field "ids" arguments with
      | Some (`List values) -> (
        match string_list values with
        | Some ids ->
          let id_fields =
            match ids with
            | [] -> []
            | id :: _ -> ["id=" ^ summary_argument id]
          in
          with_summary
            (["action=\"remove\""] @ id_fields
             @ [Printf.sprintf "ids=%d" (List.length ids)])
        | None -> None)
      | Some _ -> None
      | None -> (
        match string_field "id" with
        | Some id ->
          with_summary ["action=\"remove\""; "id=" ^ summary_argument id]
        | None -> None))
    | Some _ | None -> None)
  | _ -> None

let details_with_replay_summary details summary =
  match summary with
  | None -> details
  | Some summary -> (
      match details with
      | Some (`Assoc fields) ->
          let fields =
            List.filter (fun (name, _) -> name <> "replaySummary") fields
          in
          Some (`Assoc (fields @ ["replaySummary", `String summary]))
      | None -> Some (`Assoc ["replaySummary", `String summary])
      | Some _ -> details)

let tool_result_summary ?details ?elapsed_seconds
    (call : Model.tool_call) (output : Tool.output) =
  tool_summary ~output ?details ?elapsed_seconds call

let tool_call_summary (call : Model.tool_call) = tool_summary call

let append_message_with_thinking store ~id ~role ~text ~thinking =
  store.Store.append_message_with_thinking_unlocked ~id ~role ~text ~thinking

let append_turn_with_thinking store ~id ~prompt ~reply ~thinking =
  store.Store.append_turn_with_thinking_unlocked ~id ~prompt ~reply ~thinking

let append_turn_content_with_thinking store ~id ~prompt ~reply ~thinking =
  store.Store.append_turn_content_with_thinking_unlocked ~id ~prompt ~reply ~thinking

let append_tool_call_with_thinking store ~id ~text ~calls ~thinking =
  store.Store.append_tool_call_with_thinking_unlocked ~id ~text ~calls ~thinking

let visible_tool_results messages =
  List.filter_map
    (fun (message : Context.message) ->
      if message.Context.role <> "toolResult" then None
      else
        match message.Context.tool_call_id with
        | None -> None
        | Some call_id -> (
          match
            Content.text (`Assoc ["content", message.Context.content])
          with
          | Ok text -> Some (call_id, text)
          | Error _ -> None))
    messages

let reconcile_read_tracker ~session_dir ~id messages =
  Read_tracker.reconcile ~session_dir ~id
    ~visible_results:(visible_tool_results messages)

let with_system_prompt system_prompt messages =
  let messages =
    List.filter (fun message -> message.Context.role <> "system") messages
  in
  if system_prompt = "" then messages
  else
    let system_message =
      { Context.role = "system"; content = `String system_prompt;
        tool_call_id = None; tool_name = None; tool_calls = []; details = None;
        thinking = None }
    in
    system_message :: messages

let make_user_message text =
  { Context.role = "user"; content = `String text;
    tool_call_id = None; tool_name = None; tool_calls = []; details = None;
    thinking = None }

let output_limit_prefix =
  "Your previous response was discarded because it reached the output token limit."

let text_tool_call_feedback =
  "Your previous response was discarded because it contained a tool call written as text, which could not be read, so no tool ran. If you meant to call a tool, call it with its arguments as one valid JSON object that matches its input schema. If you meant to show tool-call syntax, put it in a code block."

let repeated_tool_failure_message =
  "Stopped this turn because the same tool call failed repeatedly. Send a new message to try a different approach."

let output_limit_finish_reason (response : Model.response) =
  match response.Model.finish_reason with
  | None -> false
  | Some reason ->
    let reason = String.lowercase_ascii (String.trim reason) in
    reason = "length" || reason = "max_tokens"

let output_limit_feedback (response : Model.response) =
  let detail =
    if response.Model.tool_calls <> [] then
      "It stopped inside a tool call; split long content or edits into smaller tool calls."
    else if String.trim response.Model.text <> "" then
      "Give a shorter answer, or put long content in a file with a tool call."
    else
      "Choose one concrete next step and do not restart the analysis."
  in
  output_limit_prefix ^ " " ^ detail

let rec canonical_json = function
  | `Assoc fields ->
    let fields =
      List.map (fun (name, value) -> name, canonical_json value) fields
      |> List.sort (fun (left, _) (right, _) -> String.compare left right)
    in
    `Assoc fields
  | `List values -> `List (List.map canonical_json values)
  | value -> value

let canonical_tool_arguments (call : Model.tool_call) =
  Yojson.Basic.to_string (canonical_json call.Model.arguments)

let fence_run line =
  let trimmed = String.trim line in
  let length = String.length trimmed in
  if length < 3 || (trimmed.[0] <> '`' && trimmed.[0] <> '~') then None
  else
    let marker = trimmed.[0] in
    let rec count index =
      if index < length && trimmed.[index] = marker then count (index + 1)
      else index
    in
    let count = count 0 in
    if count >= 3 then Some (marker, count) else None

let closing_fence line (marker, minimum) =
  match fence_run line with
  | Some (actual, count) when actual = marker && count >= minimum ->
    let trimmed = String.trim line in
    let rest = String.sub trimmed count (String.length trimmed - count) in
    String.trim rest = ""
  | _ -> false

let strip_inline_code line =
  let length = String.length line in
  let buffer = Buffer.create length in
  let rec run_end index =
    if index < length && line.[index] = '`' then run_end (index + 1) else index
  in
  let find_closing start delimiter =
    let rec search index =
      if index >= length then None
      else if line.[index] <> '`' then search (index + 1)
      else
        let finish = run_end index in
        let count = finish - index in
        if count = delimiter then Some index else search finish
    in
    search start
  in
  let rec loop index =
    if index >= length then ()
    else if line.[index] <> '`' then (
      Buffer.add_char buffer line.[index];
      loop (index + 1))
    else
      let finish = run_end index in
      let delimiter = finish - index in
      match find_closing finish delimiter with
      | Some closing -> loop (closing + delimiter)
      | None ->
        Buffer.add_substring buffer line index delimiter;
        loop finish
  in
  loop 0;
  Buffer.contents buffer

(* Only prose outside Markdown code is inspected for textual tool calls. *)
let prose_outside_code text =
  let flush buffer segments =
    let value = Buffer.contents buffer in
    Buffer.clear buffer;
    if value = "" then segments else value :: segments
  in
  let rec loop fence buffer segments = function
    | [] ->
      let segments = flush buffer segments in
      List.rev segments |> List.map strip_inline_code |> String.concat "\n"
    | line :: rest -> (
      match fence with
      | Some marker when closing_fence line marker -> loop None buffer segments rest
      | Some _ -> loop fence buffer segments rest
      | None -> (
        match fence_run line with
        | Some marker ->
          let segments = flush buffer segments in
          loop (Some marker) buffer segments rest
        | None ->
          Buffer.add_string buffer line;
          Buffer.add_char buffer '\n';
          loop None buffer segments rest))
  in
  loop None (Buffer.create 256) [] (String.split_on_char '\n' text)

let string_contains_from text fragment start =
  let length = String.length text in
  let fragment_length = String.length fragment in
  let rec loop index =
    if index + fragment_length > length then false
    else if String.sub text index fragment_length = fragment then true
    else loop (index + 1)
  in
  if fragment_length = 0 then true else loop start

let string_contains text fragment = string_contains_from text fragment 0

let string_index_from text fragment start =
  let length = String.length text in
  let fragment_length = String.length fragment in
  let rec loop index =
    if index + fragment_length > length then None
    else if String.sub text index fragment_length = fragment then Some index
    else loop (index + 1)
  in
  if fragment_length = 0 then Some start else loop start

let textual_tool_syntax prose =
  List.exists
    (fun marker -> string_contains prose marker)
    ["<tool_call>"; "</tool_call>"; "<function="; "[TOOL_CALLS]";
     "<|tool_call"; "<function_calls>"; "<invoke name=";
     "｜tool_call"; "tool_call｜"]

let json_container_end text start =
  let length = String.length text in
  let rec scan index stack in_string escaped =
    if index >= length then None
    else
      let character = text.[index] in
      if in_string then
        if escaped then scan (index + 1) stack true false
        else if character = '\\' then scan (index + 1) stack true true
        else if character = '"' then scan (index + 1) stack false false
        else scan (index + 1) stack true false
      else
        match character with
        | '"' -> scan (index + 1) stack true false
        | '{' -> scan (index + 1) ('}' :: stack) false false
        | '[' -> scan (index + 1) (']' :: stack) false false
        | '}' | ']' -> (
          match stack with
          | expected :: rest when character = expected ->
            if rest = [] then Some (index + 1)
            else scan (index + 1) rest false false
          | _ -> None)
        | _ -> scan (index + 1) stack false false
  in
  if start >= length || (text.[start] <> '{' && text.[start] <> '[') then None
  else
    let expected = if text.[start] = '{' then '}' else ']' in
    scan (start + 1) [expected] false false

let json_object_or_array_at text start =
  match json_container_end text start with
  | None -> false
  | Some finish -> (
    try
      match Yojson.Basic.from_string (String.sub text start (finish - start)) with
      | `Assoc _ | `List _ -> true
      | _ -> false
    with Yojson.Json_error _ -> false)

let skip_json_separator text index =
  let length = String.length text in
  let rec whitespace index =
    if index < length && (text.[index] = ' ' || text.[index] = '\t'
                          || text.[index] = '\r' || text.[index] = '\n')
    then whitespace (index + 1)
    else index
  in
  let index = whitespace index in
  if index < length && (text.[index] = ':' || text.[index] = '=') then
    whitespace (index + 1)
  else index

let tool_name_character character =
  match character with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true
  | _ -> Char.code character >= 128

let offered_tool_name schema =
  match Util.field "function" schema with
  | Some function_ -> Util.string_field "name" function_
  | None -> Util.string_field "name" schema

let known_tool_name_followed_by_json prose schemas =
  let names = List.filter_map offered_tool_name schemas in
  let rec any_name = function
    | [] -> false
    | name :: rest ->
      if name = "" then any_name rest
      else
        let name_length = String.length name in
        let length = String.length prose in
        let rec occurrences index =
          if index + name_length > length then false
          else
            let matches = String.sub prose index name_length = name in
            let left_ok =
              index = 0 || not (tool_name_character prose.[index - 1])
            in
            let finish = index + name_length in
            let right_ok =
              finish = length || not (tool_name_character prose.[finish])
            in
            let json =
              let start = skip_json_separator prose finish in
              start < length && json_object_or_array_at prose start
            in
            if matches && left_ok && right_ok && json then true
            else occurrences (index + 1)
        in
        occurrences 0 || any_name rest
  in
  any_name names

(* Remove tool-call markup from prose while keeping legitimate text intact.
   Fenced code blocks and inline code spans are copied verbatim, so markup shown
   inside them survives. When a response carries structured tool calls as well
   as raw markup in its text, the structured calls are the sole disposition and
   the markup must not be persisted as assistant content. *)
let strip_tool_call_markup ~(tools : tool_capability) text =
  let names = List.filter_map offered_tool_name tools.schemas in
  (* Strip markup from one prose region, which contains no fenced code. *)
  let strip_region region =
    let length = String.length region in
    let buffer = Buffer.create length in
    let has_prefix_at index prefix =
      let prefix_length = String.length prefix in
      index + prefix_length <= length
      && String.sub region index prefix_length = prefix
    in
    let line_end_from start =
      match string_index_from region "\n" start with
      | Some newline -> newline
      | None -> length
    in
    (* Search for a fragment within the current line only. *)
    let line_index_from fragment start =
      let line_end = line_end_from start in
      let rec loop index =
        if index + String.length fragment > line_end then None
        else if String.sub region index (String.length fragment) = fragment then
          Some index
        else loop (index + 1)
      in
      if start >= line_end then None else loop start
    in
    let skip_space index =
      let rec loop index =
        if index < length && (region.[index] = ' ' || region.[index] = '\t'
                              || region.[index] = '\r')
        then loop (index + 1)
        else index
      in
      loop index
    in
    (* End of a bracket-balanced JSON object or array at or after [start].
       Skips whitespace including newlines so a payload on the following line
       is consumed. *)
    let json_end_from start =
      let rec skip_all_ws idx =
        if idx < length && (region.[idx] = ' ' || region.[idx] = '\t'
                            || region.[idx] = '\r' || region.[idx] = '\n')
        then skip_all_ws (idx + 1)
        else idx
      in
      let start = skip_all_ws start in
      if start < length && (region.[start] = '{' || region.[start] = '[') then
        json_container_end region start
      else None
    in
    (* End of a JSON object or array that Yojson accepts at or after [start]. *)
    let valid_json_end_from start =
      let start = skip_space start in
      if start < length && (region.[start] = '{' || region.[start] = '[') then
        match json_container_end region start with
        | Some json_end when json_object_or_array_at region start -> Some json_end
        | _ -> None
      else None
    in
    (* After a JSON payload, consume optional closing tags in order. Only
       skips whitespace when a closing tag is actually found. *)
    let consume_closing_tags index closers =
      let rec skip_all_ws idx =
        if idx < length && (region.[idx] = ' ' || region.[idx] = '\t'
                            || region.[idx] = '\r' || region.[idx] = '\n')
        then skip_all_ws (idx + 1)
        else idx
      in
      let rec loop pos = function
        | [] -> pos
        | closer :: rest -> (
          let ws_end = skip_all_ws pos in
          if has_prefix_at ws_end closer then
            loop (ws_end + String.length closer) rest
          else pos)
      in
      loop index closers
    in
    (* `[TOOL_CALLS]name[ARGS]payload` with optional closing tags.
       Closing tags and [ARGS] are searched within the current line only. *)
    let bracket_call_span index =
      let payload_start = index + String.length "[TOOL_CALLS]" in
      match line_index_from "[/TOOL_CALLS]" payload_start with
      | Some close -> Some (close + String.length "[/TOOL_CALLS]")
      | None -> (
        match line_index_from "[ARGS]" payload_start with
        | Some args ->
          let json_start = args + String.length "[ARGS]" in
          (match json_end_from json_start with
           | Some json_end ->
             let finish =
               consume_closing_tags json_end ["[/ARGS]"; "[/TOOL_CALLS]"]
             in
             Some finish
           | None ->
             (* Malformed payload: drop the rest of the line. *)
             Some (line_end_from json_start))
        | None -> Some payload_start)
    in
    (* Shared logic for tag-wrapped payloads like <tool_call>...</tool_call>
       and <function=name>...</function>. The closing tag is searched within
       the current line; if absent, a balanced JSON payload is consumed. *)
    let payload_span index open_len close_tag =
      let payload_start = index + open_len in
      match line_index_from close_tag payload_start with
      | Some close -> Some (close + String.length close_tag)
      | None -> (
        match json_end_from payload_start with
        | Some json_end -> Some (consume_closing_tags json_end [close_tag])
        | None -> Some payload_start)
    in
    let tool_call_span index =
      payload_span index (String.length "<tool_call>") "</tool_call>"
    in
    (* `<function=name>payload</function>`. Without a `>` on the line,
       consume through the end of the line. *)
    let function_call_span index =
      let name_start = index + String.length "<function=" in
      match line_index_from ">" name_start with
      | None -> Some (line_end_from name_start)
      | Some bracket ->
        let open_len = bracket + 1 - index in
        payload_span index open_len "</function>"
    in
    (* `<function_calls>...</function_calls>`. *)
    let function_calls_span index =
      payload_span index (String.length "<function_calls>") "</function_calls>"
    in
    (* `<invoke name="...">...</invoke>`. Without a `>` on the line,
       consume through the end of the line. *)
    let invoke_span index =
      let name_start = index + String.length "<invoke name=" in
      match line_index_from ">" name_start with
      | None -> Some (line_end_from name_start)
      | Some bracket ->
        let open_len = bracket + 1 - index in
        payload_span index open_len "</invoke>"
    in
    (* `<|tool_call...>` token through its `>`, optional JSON payload,
       optional `<|end...>` token. *)
    let pipe_call_span index =
      let token_start = index + String.length "<|tool_call" in
      match line_index_from ">" token_start with
      | None -> Some token_start
      | Some bracket ->
        let payload_start = bracket + 1 in
        let after_json =
          match json_end_from payload_start with
          | Some json_end -> json_end
          | None -> payload_start
        in
        Some (consume_closing_tags after_json ["<|end|>"])
    in
    (* A `<...>` tag on the line that contains a fullwidth tool_call marker
       (e.g. `<|DSML|tool_calls>`). Removes the whole tag. *)
    let fullwidth_tag_span index =
      if region.[index] <> '<' then None
      else
        let line_end = line_end_from index in
        let rec find_close i =
          if i >= line_end then None
          else if region.[i] = '>' then Some i
          else find_close (i + 1)
        in
        match find_close (index + 1) with
        | None -> None
        | Some close ->
          let tag = String.sub region index (close + 1 - index) in
          if string_contains tag "｜tool_call" || string_contains tag "tool_call｜"
          then Some (close + 1)
          else None
    in
    (* A bare fullwidth marker (not inside a tag). *)
    let bare_fullwidth_span index =
      if has_prefix_at index "｜tool_call｜" then
        Some (index + String.length "｜tool_call｜")
      else if has_prefix_at index "｜tool_call" then
        Some (index + String.length "｜tool_call")
      else if has_prefix_at index "tool_call｜" then
        Some (index + String.length "tool_call｜")
      else None
    in
    (* An offered tool name followed by a JSON object or array. *)
    let known_name_span index =
      if index > 0 && tool_name_character region.[index - 1] then None
      else
        let rec try_names = function
          | [] -> None
          | name :: rest ->
            let name_length = String.length name in
            if name = "" || index + name_length > length
               || String.sub region index name_length <> name
            then try_names rest
            else
              let finish = index + name_length in
              let right_ok =
                finish = length || not (tool_name_character region.[finish])
              in
              if not right_ok then try_names rest
              else
                let json_start = skip_json_separator region finish in
                (match valid_json_end_from json_start with
                 | Some json_end -> Some json_end
                 | None -> try_names rest)
        in
        try_names names
    in
    (* Exclusive end of the markup construct starting at [index], if any. *)
    let markup_span_at index =
      if has_prefix_at index "[TOOL_CALLS]" then bracket_call_span index
      else if has_prefix_at index "<tool_call>" then tool_call_span index
      else if has_prefix_at index "</tool_call>" then
        Some (index + String.length "</tool_call>")
      else if has_prefix_at index "[/TOOL_CALLS]" then
        Some (index + String.length "[/TOOL_CALLS]")
      else if has_prefix_at index "[/ARGS]" then
        Some (index + String.length "[/ARGS]")
      else if has_prefix_at index "<function=" then function_call_span index
      else if has_prefix_at index "</function>" then
        Some (index + String.length "</function>")
      else if has_prefix_at index "<function_calls>" then function_calls_span index
      else if has_prefix_at index "</function_calls>" then
        Some (index + String.length "</function_calls>")
      else if has_prefix_at index "<invoke name=" then invoke_span index
      else if has_prefix_at index "</invoke>" then
        Some (index + String.length "</invoke>")
      else if has_prefix_at index "<|tool_call" then pipe_call_span index
      else (
        match fullwidth_tag_span index with
        | Some finish -> Some finish
        | None -> (
          match bare_fullwidth_span index with
          | Some finish -> Some finish
          | None -> known_name_span index))
    in
    let rec copy_inline_code index =
      let rec run_end index =
        if index < length && region.[index] = '`' then run_end (index + 1)
        else index
      in
      let finish = run_end index in
      let delimiter = finish - index in
      (* Bound the closing-run search to the current line. *)
      let line_end = line_end_from index in
      let find_closing start =
        let rec search index =
          if index >= line_end then None
          else if region.[index] <> '`' then search (index + 1)
          else
            let run_finish = run_end index in
            if run_finish - index = delimiter then Some index
            else search run_finish
        in
        search start
      in
      match find_closing finish with
      | Some closing ->
        Buffer.add_substring buffer region index (closing + delimiter - index);
        scan (closing + delimiter)
      | None ->
        Buffer.add_substring buffer region index delimiter;
        scan finish
    and scan index =
      if index >= length then ()
      else if region.[index] = '`' then copy_inline_code index
      else
        match markup_span_at index with
        | Some finish when finish > index -> scan finish
        | _ ->
          Buffer.add_char buffer region.[index];
          scan (index + 1)
    in
    scan 0;
    Buffer.contents buffer
  in
  (* Split into prose regions and verbatim fenced code lines, strip the prose
     regions, and join the chunks with their original line breaks. *)
  let chunks = ref [] in
  let prose_lines = ref [] in
  let flush_prose () =
    match List.rev !prose_lines with
    | [] -> ()
    | lines ->
      prose_lines := [];
      chunks := strip_region (String.concat "\n" lines) :: !chunks
  in
  let add_verbatim line = chunks := line :: !chunks in
  let rec loop fence = function
    | [] -> flush_prose ()
    | line :: rest -> (
      match fence with
      | Some marker when closing_fence line marker ->
        flush_prose ();
        add_verbatim line;
        loop None rest
      | Some _ ->
        add_verbatim line;
        loop fence rest
      | None -> (
        match fence_run line with
        | Some marker ->
          flush_prose ();
          add_verbatim line;
          loop (Some marker) rest
        | None ->
          prose_lines := line :: !prose_lines;
          loop None rest))
  in
  loop None (String.split_on_char '\n' text);
  String.concat "\n" (List.rev !chunks)

let response_has_text_tool_call ~tools (response : Model.response) =
  response.Model.tool_calls = []
  &&
  let prose = prose_outside_code response.Model.text in
  textual_tool_syntax prose
  || known_tool_name_followed_by_json prose tools.schemas

let compaction_model_summary ~model plan =
  let request = make_user_message (Compaction.handoff_request plan) in
  if Cancel.cancel_requested () then plan.Compaction.summary, None
  else
    match
      model.Model.complete_detailed ~on_text_delta:(fun _ -> ())
        ~messages:[request] ~tools:[]
    with
    | Ok response ->
      let summary = String.trim response.Model.text in
      let summary =
        if summary = "" then plan.Compaction.summary
        else Compaction.finalize_summary summary
      in
      summary, Some response
    | Error _ -> plan.Compaction.summary, None

let maybe_auto_compact ~store ~model ~id ~settings ~session ~estimate_messages
    ~before_message_count ~last_prompt_tokens ~auto_compact_attempted
    ~on_context_compacted ~on_summary_call =
  match settings.enabled, (model.Model.config).Model.context_window,
        !auto_compact_attempted with
  | true, Some context_window, false ->
    let estimated = estimate_tokens estimate_messages in
    let usage =
      match !last_prompt_tokens with
      | Some value -> max value estimated
      | None -> estimated
    in
    let percent_threshold =
      (float_of_int context_window *. float_of_int settings.percent) /. 100.
    in
    let threshold =
      if settings.max_tokens > 0 then
        min percent_threshold (float_of_int settings.max_tokens)
      else percent_threshold
    in
    if float_of_int usage < threshold then Ok (session, false)
    else
      (match Compaction.plan session ~keep_user_turns:settings.keep_user_turns with
       | Error error when Compaction.is_nothing_to_compact error -> Ok (session, false)
       | Error error -> Error error
       | Ok plan ->
         let summary, summary_response = compaction_model_summary ~model plan in
         (match summary_response with
          | Some response -> on_summary_call response
          | None -> ());
         (match
            store.Store.compact_auto_with_summary_unlocked ~id
              ~keep_user_turns:settings.keep_user_turns ~summary
          with
          | Error error when Compaction.is_nothing_to_compact error -> Ok (session, false)
          | Error error -> Error error
          | Ok entry_id ->
            auto_compact_attempted := true;
            last_prompt_tokens := None;
            Read_tracker.reset ~session_dir:store.Store.session_dir ~id;
            let* after_session = store.Store.read ~id in
            let* after_messages = Context.messages after_session in
            on_context_compacted
              { entry_id;
                keep_user_turns = settings.keep_user_turns;
                before_messages = before_message_count;
                after_messages = List.length after_messages };
            Ok (after_session, true)))
  | true, Some _, true
  | true, None, _
  | false, _, _ -> Ok (session, false)

let prepare_chat_messages ~on_summary_call ~system_prompt ~model
    ~store ~id ~prompt ~settings ~on_context_compacted =
  let* session = store.Store.read ~id in
  let* durable_messages = Context.messages session in
  let model_messages =
    Context.compact_old_tool_results ~keep_recent_turns:3 durable_messages
  in
  let user_message = make_user_message prompt in
  let estimate_messages =
    with_system_prompt system_prompt (model_messages @ [user_message])
  in
  let* () =
    Image.validate_request
      ~supports_images:model.Model.config.Model.supports_images
      (List.map
         (fun message -> message.Context.role, message.Context.content)
         estimate_messages)
  in
  let auto_compact_attempted = ref false in
  let last_prompt_tokens = ref (last_prompt_tokens_from_session session) in
  let* session, compacted =
    maybe_auto_compact ~store ~model ~id ~settings ~session ~estimate_messages
      ~before_message_count:(List.length durable_messages) ~last_prompt_tokens
      ~auto_compact_attempted ~on_context_compacted ~on_summary_call
  in
  let* durable_messages =
    if compacted then Context.messages session else Ok durable_messages
  in
  let model_messages =
    Context.compact_old_tool_results ~keep_recent_turns:3 durable_messages
  in
  reconcile_read_tracker ~session_dir:store.Store.session_dir ~id model_messages;
  let messages = with_system_prompt system_prompt (model_messages @ [user_message]) in
  let* () =
    Image.validate_request
      ~supports_images:model.Model.config.Model.supports_images
      (List.map
         (fun message -> message.Context.role, message.Context.content)
         messages)
  in
  Ok messages

let run_chat_with_system_prompt ~system_prompt ~model ~store ~id ~prompt =
  let* settings = auto_compact_settings () in
  Store.with_capability_run_lock store ~id (fun () ->
      let* messages =
        prepare_chat_messages ~on_summary_call:(fun _ -> ()) ~system_prompt ~model
          ~store ~id ~prompt ~settings ~on_context_compacted:(fun _ -> ())
      in
      let* reply = model.Model.complete ~messages in
      let* _ = store.append_turn_unlocked ~id ~prompt ~reply in
      Ok reply)

let run_chat ~model ~store ~id ~prompt =
  run_chat_with_system_prompt ~system_prompt:"" ~model ~store ~id ~prompt

let run_chat_with_system_prompt_and_metadata ~system_prompt ~metadata ~model ~store ~id
    ~prompt =
  let* settings = auto_compact_settings () in
  Store.with_capability_run_lock store ~id (fun () ->
      let summary_usage = ref Model.empty_usage in
      let summary_calls = ref 0 in
      let on_summary_call response =
        summary_calls := !summary_calls + 1;
        summary_usage := Model.add_usage !summary_usage response.Model.usage
      in
      let* messages =
        prepare_chat_messages ~on_summary_call ~system_prompt ~model ~store ~id
          ~prompt ~settings ~on_context_compacted:(fun _ -> ())
      in
      let* response =
        model.Model.complete_detailed ~on_text_delta:(fun _ -> ()) ~messages ~tools:[]
      in
      let* _ =
        append_turn_with_thinking store ~id ~prompt ~reply:response.Model.text
          ~thinking:response.Model.thinking
      in
      let* _ =
        store.append_usage_with_metadata_unlocked ~id
          ~model_calls:(1 + !summary_calls)
          ~usage:(Model.add_usage !summary_usage response.Model.usage) ~metadata
      in
      Ok response.Model.text)

let run_chat_with_metadata ~metadata ~model ~store ~id ~prompt =
  run_chat_with_system_prompt_and_metadata ~system_prompt:"" ~metadata ~model ~store ~id
    ~prompt

let cancellation_check () =
  if Cancel.cancel_requested () then Error Cancel.cancellation_message else Ok ()

let compact_context_keep_user_turns call =
  match call.Model.arguments with
  | `Assoc fields -> (
    match List.assoc_opt "keep_user_turns" fields with
    | None -> Ok 1
    | Some (`Int value) when value >= 0 -> Ok value
    | Some _ -> Error "keep_user_turns must be a non-negative integer")
  | _ -> Error "compact_context arguments must be an object"

let compact_context_error error =
  { Tool.stdout = ""; stderr = error; exit_code = 1; truncated = false }

let compact_context_result ~store ~model ~id ~on_summary_call ~call =
  match compact_context_keep_user_turns call with
  | Error error ->
    Ok
      (compact_context_error error,
       Some (`Assoc ["error", `String error]), None)
  | Ok keep_user_turns -> (
    let result =
      let* before_session = store.Store.read ~id in
      let* before_messages = Context.messages before_session in
      match Compaction.plan before_session ~keep_user_turns with
      | Error error when Compaction.is_nothing_to_compact error -> Ok None
      | Error error -> Error error
      | Ok plan ->
        let summary, summary_response = compaction_model_summary ~model plan in
        (match summary_response with
         | Some response -> on_summary_call response
         | None -> ());
        (match
           store.Store.compact_auto_with_summary_unlocked ~id ~keep_user_turns
             ~summary
         with
         | Error error when Compaction.is_nothing_to_compact error -> Ok None
         | Error error -> Error error
         | Ok entry_id ->
           Read_tracker.reset ~session_dir:store.Store.session_dir ~id;
           let* after_session = store.Store.read ~id in
           let* after_messages = Context.messages after_session in
           Ok
             (Some
                (entry_id, List.length before_messages,
                 List.length after_messages)))
    in
    match result with
    | Error error -> Error error
    | Ok None ->
      Ok
        (compact_context_error Compaction.nothing_to_compact,
         Some (`Assoc ["error", `String Compaction.nothing_to_compact]), None)
    | Ok (Some (entry_id, before_messages, after_messages)) ->
      let output =
        { Tool.stdout =
            Printf.sprintf
              "entryId=%s keepUserTurns=%d beforeMessages=%d afterMessages=%d"
              entry_id keep_user_turns before_messages after_messages;
          stderr = ""; exit_code = 0; truncated = false }
      in
      let details =
        `Assoc
          ["entryId", `String entry_id;
           "keepUserTurns", `Int keep_user_turns;
           "beforeMessages", `Int before_messages;
           "afterMessages", `Int after_messages]
      in
      let compaction =
        { entry_id; keep_user_turns; before_messages; after_messages }
      in
      Ok (output, Some details, Some compaction))

let view_image_root store id =
  let* project = Project.of_env () in
  match project with
  | Some attachment -> Ok attachment.Project.directory
  | None -> (
    try
      let session_dir = Unix.realpath store.Store.session_dir in
      let workspace = Unix.realpath (Filename.concat session_dir (id ^ ".workspace")) in
      if Filename.dirname workspace <> session_dir
         || Filename.basename workspace <> id ^ ".workspace" then
        Error "workspace escapes the session directory"
      else Ok workspace
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error
        (Printf.sprintf "%s %s: %s" operation argument (Unix.error_message error))
    | Sys_error message -> Error message)

let view_image_failure error =
  { Tool.stdout = ""; stderr = error; exit_code = 1; truncated = false }, None

let view_image_intercept ~store ~model ~id call =
  match Util.string_field "path" call.Model.arguments with
  | None -> view_image_failure "path must be a string"
  | Some path ->
    if not model.Model.config.Model.supports_images then
      view_image_failure
        (Printf.sprintf "model %s/%s does not support image input"
           model.Model.config.Model.provider model.Model.config.Model.model_id)
    else
      match view_image_root store id with
      | Error error -> view_image_failure error
      | Ok root -> (
        match Image.load_path ~root ~relative_only:true path with
        | Error error -> view_image_failure error
        | Ok image ->
          let output =
            { Tool.stdout =
                Printf.sprintf "loaded %s" (Image.placeholder image);
              stderr = ""; exit_code = 0; truncated = false }
          in
          let content =
            Image.make_user_content
              ~text:("Image loaded from " ^ path) [image]
          in
          output, Some content)

let tool_allowed tools name =
  List.exists
    (fun schema ->
      match Util.field "function" schema with
      | Some function_json -> Util.string_field "name" function_json = Some name
      | None -> Util.string_field "name" schema = Some name)
    tools.schemas

let run_tools_with_system_prompt_and_metadata_impl ~use_thinking_callback
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~on_tool_call ~id
    ~prompt_content ~max_turns ~drain_queues =
  let* settings = auto_compact_settings () in
  let* recovery_settings = tool_recovery_settings () in
  Store.with_capability_run_lock store ~id (fun () ->
      let* () = cancellation_check () in
      let user_message =
        { Context.role = "user"; content = prompt_content;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None;
          thinking = None }
      in
      let tool_results = ref [] in
      let usage = ref Model.empty_usage in
      let model_calls = ref 0 in
      let ephemeral_feedback = ref [] in
      let output_limit_retries = ref 0 in
      let text_tool_call_retries = ref 0 in
      let last_tool_failure = ref None in
      let auto_compact_attempted = ref false in
      let last_prompt_tokens = ref None in
      let last_prompt_tokens_initialised = ref false in
      let mark_attempted () = auto_compact_attempted := true in
      let note_compaction event =
        last_prompt_tokens := None;
        on_context_compacted event
      in
      let current_run reply error =
        { reply; tool_results = List.rev !tool_results; error;
          usage = !usage; model_calls = !model_calls }
      in
      let append_queued content =
        Result.map ignore
          (store.Store.append_message_content_unlocked ~id ~role:"user" ~content)
      in
      let drain_queues ~final_turn include_follow_up =
        drain_queues ~include_follow_up ~final_turn ~append:append_queued ()
      in
      let with_ephemeral_feedback messages = messages @ !ephemeral_feedback in
      let storage_call (call : Model.tool_call) =
        match call.Model.argument_error with
        | Some _ -> { call with Model.arguments = `Assoc [] }
        | None -> call
      in
      let rec run_calls = function
        | [] -> Ok ()
        | call :: rest -> (
          let* () = cancellation_check () in
          let argument_error = call.Model.argument_error in
          let call = storage_call call in
          let call_summary = tool_call_summary call in
          let started_at =
            match call_summary with
            | Some _ when timeout_capable_tool call.Model.name ->
                Some (Unix.gettimeofday ())
            | _ -> None
          in
          (match call_summary with
           | Some summary ->
               on_tool_call (call.Model.id, call.Model.name, summary, started_at)
           | None -> ());
          let viewed_image_content = ref None in
          let output_details =
            match argument_error with
            | Some error ->
              let message = Printf.sprintf "invalid tool call arguments: %s" error in
              Ok
                ({ Tool.stdout = ""; stderr = message; exit_code = 125;
                   truncated = false }, None, None)
            | None ->
              if call.Model.name = "state" && tool_allowed tools call.Model.name then
                Ok
                  (match
                     State_snapshot.project ?metadata ~usage:!usage
                       ~model_calls:!model_calls
                       ~session_dir:store.Store.session_dir ~id ()
                   with
                   | Ok json ->
                     ({ Tool.stdout = Yojson.Basic.pretty_to_string json;
                        stderr = ""; exit_code = 0; truncated = false }, None, None)
                   | Error error ->
                     ({ Tool.stdout = ""; stderr = error; exit_code = 125;
                        truncated = false }, None, None))
              else if call.Model.name = "compact_context" && tool_allowed tools call.Model.name then
                let on_summary_call response =
                  usage := Model.add_usage !usage response.Model.usage;
                  model_calls := !model_calls + 1
                in
                compact_context_result ~store ~model ~id ~on_summary_call ~call
              else if call.Model.name = "view_image" && tool_allowed tools call.Model.name then (
                let output, content = view_image_intercept ~store ~model ~id call in
                viewed_image_content := content;
                Ok (output, None, None))
              else
                Ok
                  (match
                     tools.execute_detailed ~store ~provider_model ~models_path
                       ~session_dir:store.Store.session_dir ~id ~call
                   with
                   | Ok (output, details) -> output, details, None
                   | Error error ->
                     { Tool.stdout = ""; stderr = error; exit_code = 125;
                       truncated = false }, None, None)
          in
          let* (output, details, compaction) = output_details in
          let* () = cancellation_check () in
          tool_results := (call.Model.id, call.Model.name, details) :: !tool_results;
          let elapsed_seconds =
            Option.map (fun started_at -> Unix.gettimeofday () -. started_at) started_at
          in
          let summary =
            tool_result_summary ?details ?elapsed_seconds call output
          in
          let result_details = details_with_replay_summary details summary in
          let result_text = tools.output_text output in
          match
            store.append_tool_result_with_details_unlocked ~id
              ~tool_call_id:call.Model.id ~tool_name:call.Model.name
              ~text:result_text
              ~is_error:(output.Tool.exit_code <> 0) ~details:result_details
          with
          | Ok _ ->
            let* () =
              match !viewed_image_content with
              | None -> Ok ()
              | Some content ->
                Result.map ignore
                  (store.append_message_content_unlocked ~id ~role:"user" ~content)
            in
            (match compaction with
             | Some event ->
               mark_attempted ();
               note_compaction event
             | None -> ());
            on_tool_result (call.Model.id, call.Model.name, details, summary);
            let failure_count =
              if output.Tool.exit_code = 0 then (
                last_tool_failure := None;
                0)
              else
                let identity =
                  (call.Model.name, canonical_tool_arguments call, result_text)
                in
                let count =
                  match !last_tool_failure with
                  | Some (previous, count) when previous = identity -> count + 1
                  | _ -> 1
                in
                last_tool_failure := Some (identity, count);
                count
            in
            if recovery_settings.max_identical_tool_failures > 0
               && failure_count >= recovery_settings.max_identical_tool_failures
            then Error repeated_tool_failure_message
            else run_calls rest
          | Error error ->
            let details =
              match details with
              | Some (`Assoc fields) ->
                Some (`Assoc (fields @ ["error", `String error]))
              | _ -> Some (`Assoc ["error", `String error])
            in
            on_tool_result (call.Model.id, call.Model.name, details, summary);
            Error error)
      in
      let rec loop first remaining =
        if remaining <= 0 then
          Error (Printf.sprintf "tool loop exceeded %d model turns" max_turns)
        else
          let* () = cancellation_check () in
          let* session = store.read ~id in
          if first && not !last_prompt_tokens_initialised then (
            last_prompt_tokens := last_prompt_tokens_from_session session;
            last_prompt_tokens_initialised := true);
          let* durable_messages = Context.messages session in
          let model_messages =
            Context.compact_old_tool_results ~keep_recent_turns:3 durable_messages
          in
          let estimate_messages =
            let messages =
              if first then model_messages @ [user_message] else model_messages
            in
            let messages = with_system_prompt system_prompt messages in
            with_ephemeral_feedback messages
          in
          let* () =
            Image.validate_request
              ~supports_images:model.Model.config.Model.supports_images
              (List.map
                 (fun message -> message.Context.role, message.Context.content)
                 estimate_messages)
          in
          let on_summary_call response =
            usage := Model.add_usage !usage response.Model.usage;
            model_calls := !model_calls + 1
          in
          let* session, compacted =
            maybe_auto_compact ~store ~model ~id ~settings ~session
              ~estimate_messages ~before_message_count:(List.length durable_messages)
              ~last_prompt_tokens ~auto_compact_attempted
              ~on_context_compacted:note_compaction ~on_summary_call
          in
          let* durable_messages =
            if compacted then Context.messages session else Ok durable_messages
          in
          let model_messages =
            Context.compact_old_tool_results ~keep_recent_turns:3 durable_messages
          in
          reconcile_read_tracker ~session_dir:store.Store.session_dir ~id
            model_messages;
          let messages =
            if first then model_messages @ [user_message] else model_messages
          in
          let messages = with_system_prompt system_prompt messages in
          let messages = with_ephemeral_feedback messages in
          let* () =
            Image.validate_request
              ~supports_images:model.Model.config.Model.supports_images
              (List.map
                 (fun message -> message.Context.role, message.Context.content)
                 messages)
          in
          let* response =
            if use_thinking_callback then
              model.Model.complete_detailed_with_thinking ~on_thinking_delta
                ~on_text_delta ~messages ~tools:tools.schemas
            else
              model.Model.complete_detailed ~on_text_delta ~messages
                ~tools:tools.schemas
          in
          let* () = cancellation_check () in
          usage := Model.add_usage !usage response.Model.usage;
          (match response.Model.usage.Model.prompt_tokens with
           | Some value -> last_prompt_tokens := Some value
           | None -> ());
          model_calls := !model_calls + 1;
          let output_retry =
            output_limit_finish_reason response && remaining > 1
            && !output_limit_retries < recovery_settings.output_limit_retries
          in
          let text_retry =
            not (output_limit_finish_reason response)
            && response_has_text_tool_call ~tools response && remaining > 1
            && !text_tool_call_retries < 3
          in
          if output_retry then (
            output_limit_retries := !output_limit_retries + 1;
            ephemeral_feedback :=
              !ephemeral_feedback
              @ [make_user_message (output_limit_feedback response)];
            loop first (remaining - 1))
          else if text_retry then (
            text_tool_call_retries := !text_tool_call_retries + 1;
            ephemeral_feedback :=
              !ephemeral_feedback @ [make_user_message text_tool_call_feedback];
            loop first (remaining - 1))
          else (
            ephemeral_feedback := [];
            text_tool_call_retries := 0;
            let persist_response () =
              if first then (
                let* _ =
                  append_turn_content_with_thinking store ~id ~prompt:prompt_content
                    ~reply:response.Model.text ~thinking:response.Model.thinking
                in
                Ok ())
              else (
                let* _ =
                  append_message_with_thinking store ~id ~role:"assistant"
                    ~text:response.Model.text ~thinking:response.Model.thinking
                in
                Ok ())
            in
            if response.Model.tool_calls = [] then (
              if remaining <= 1 then (
                (* Probe before persisting the last response: pending work would
                   require another model turn and must produce the max-turn error. *)
                let* pending = drain_queues ~final_turn:true true in
                if pending then
                  Error (Printf.sprintf "tool loop exceeded %d model turns" max_turns)
                else (
                  let* () = persist_response () in
                  Ok (current_run (Some response.Model.text) None)))
              else (
                let* () = persist_response () in
                let* drained = drain_queues ~final_turn:false true in
                if drained then loop false (remaining - 1)
                else Ok (current_run (Some response.Model.text) None)))
            else if remaining <= 1 then
              Error (Printf.sprintf "tool loop exceeded %d model turns" max_turns)
            else (
              let* () =
                if first then (
                  let* _ =
                    store.append_message_content_unlocked ~id ~role:"user"
                      ~content:prompt_content
                  in
                  Ok ())
                else Ok ()
              in
              let calls =
                List.map
                  (fun call ->
                    let call = storage_call call in
                    call.Model.id, call.Model.name, call.Model.arguments)
                  response.Model.tool_calls
              in
              let text = strip_tool_call_markup ~tools response.Model.text in
              let* _ =
                append_tool_call_with_thinking store ~id ~text ~calls
                  ~thinking:response.Model.thinking
              in
              let* () = run_calls response.Model.tool_calls in
              let* _ = drain_queues ~final_turn:false false in
              loop false (remaining - 1)))
      in
      let cancelled_run run =
        { run with reply = None; error = Some Cancel.cancellation_message }
      in
      let run =
        match loop true max_turns with
        | Ok run -> run
        | Error error -> current_run None (Some error)
      in
      let run =
        if Cancel.cancel_requested () then cancelled_run run else run
      in
      if !model_calls = 0 then Ok run
      else
        (* A usage append failure is fatal after model calls. Keep the detailed
           error result but suppress the reply, even when the turn is durable. *)
        match
          (match metadata with
           | Some metadata ->
             store.append_usage_with_metadata_unlocked ~id ~model_calls:!model_calls
               ~usage:!usage ~metadata
           | None -> store.append_usage_unlocked ~id ~model_calls:!model_calls ~usage:!usage)
        with
        | Ok _ ->
          if Cancel.cancel_requested () then Ok (cancelled_run run) else Ok run
        | Error error ->
          if Cancel.cancel_requested () then Ok (cancelled_run run)
          else
            let usage_error =
              Printf.sprintf "failed to append usage record: %s" error
            in
            let error =
              match run.error with
              | None -> usage_error
              | Some previous -> previous ^ "; " ^ usage_error
            in
            Ok { run with reply = None; error = Some error })

let run_tools_with_system_prompt_and_metadata_and_compaction_callback
    ~system_prompt ~metadata ~model ~store ~tools ~provider_model ~models_path
    ~on_text_delta ~on_tool_result ~on_context_compacted ~id ~prompt ~max_turns =
  run_tools_with_system_prompt_and_metadata_impl ~use_thinking_callback:false
    ~on_thinking_delta:(fun _ -> ()) ~on_context_compacted ~system_prompt ~metadata
    ~model ~store ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result
    ~on_tool_call:(fun _ -> ()) ~id ~prompt_content:(`String prompt) ~max_turns
    ~drain_queues:no_queue_drain

let run_tools_with_system_prompt_and_metadata ~system_prompt ~metadata ~model ~store ~tools
    ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns =
  run_tools_with_system_prompt_and_metadata_and_compaction_callback ~system_prompt
    ~metadata ~model ~store ~tools ~provider_model ~models_path ~on_text_delta
    ~on_tool_result ~on_context_compacted:(fun _ -> ()) ~id ~prompt ~max_turns

let run_tools_with_thinking_and_compaction_callbacks ~on_thinking_delta
    ~on_context_compacted ~system_prompt ~metadata ~model ~store ~tools
    ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns =
  run_tools_with_system_prompt_and_metadata_impl ~use_thinking_callback:true
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result
    ~on_tool_call:(fun _ -> ()) ~id ~prompt_content:(`String prompt) ~max_turns
    ~drain_queues:no_queue_drain

let run_tools_with_thinking_and_compaction_callbacks_content
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id
    ~prompt_content ~max_turns =
  run_tools_with_system_prompt_and_metadata_impl ~use_thinking_callback:true
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result
    ~on_tool_call:(fun _ -> ()) ~id ~prompt_content ~max_turns
    ~drain_queues:no_queue_drain

let run_tools_with_thinking_and_compaction_callbacks_content_and_queue_drain
    ~drain_queues ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata
    ~model ~store ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result
    ~on_tool_call ~id ~prompt_content ~max_turns =
  run_tools_with_system_prompt_and_metadata_impl ~use_thinking_callback:true
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~on_tool_call ~id
    ~prompt_content ~max_turns ~drain_queues

let run_tools_with_thinking_callback ~on_thinking_delta ~system_prompt ~metadata ~model
    ~store ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id ~prompt
    ~max_turns =
  run_tools_with_thinking_and_compaction_callbacks ~on_thinking_delta
    ~on_context_compacted:(fun _ -> ()) ~system_prompt ~metadata ~model ~store ~tools
    ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns

let run_tools_with_metadata ~metadata ~model ~store ~tools ~provider_model ~models_path
    ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns =
  run_tools_with_system_prompt_and_metadata ~system_prompt:"" ~metadata ~model ~store ~tools
    ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns

let run_tools_with_system_prompt ~system_prompt ~model ~store ~tools ~provider_model
    ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns =
  run_tools_with_system_prompt_and_metadata ~system_prompt ~metadata:None ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id ~prompt
    ~max_turns

let run_tools ~model ~store ~tools ~provider_model ~models_path
    ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns =
  run_tools_with_system_prompt ~system_prompt:"" ~model ~store ~tools ~provider_model
    ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns
