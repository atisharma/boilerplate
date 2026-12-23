let ( let* ) = Result.bind

type tool_capability = {
  schemas : Yojson.Basic.t list;
  execute_detailed :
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
  Ok { enabled; percent; keep_user_turns }

let max_estimate_chars = 16_777_216

let bounded_add a b =
  if a >= max_estimate_chars || b >= max_estimate_chars - a then
    max_estimate_chars
  else a + b

let json_length json = String.length (Yojson.Basic.to_string json)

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
    | Some details -> json_length details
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

let summary_status output =
  if output.Tool.exit_code = 0 then "(ok)"
  else Printf.sprintf "(exit %d)" output.Tool.exit_code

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

let tool_result_summary (call : Model.tool_call) (output : Tool.output) =
  let arguments = call.Model.arguments in
  let with_status fields =
    Some
      (String.concat " "
         (call.Model.name :: (fields @ [summary_status output])))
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
      with_status fields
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
      with_status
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
      with_status fields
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
      with_status fields
    | None -> None)
  | "scratchpad" -> (
    match string_field "action" with
    | Some "list" ->
      with_status
        ["action=\"list\""; Printf.sprintf "count=%d" (scratchpad_list_count output)]
    | Some "add" ->
      let id =
        match string_field "id" with
        | Some id -> Some id
        | None -> scratchpad_confirmation_id output "added "
      in
      let id_field =
        match id with
        | Some id -> "id=" ^ summary_argument id
        | None -> "id=unknown"
      in
      with_status ["action=\"add\""; id_field; "count=1"]
    | Some "update" -> (
      match string_field "id" with
      | Some id ->
        with_status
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
          with_status
            (["action=\"remove\""] @ id_fields
             @ [Printf.sprintf "ids=%d" (List.length ids);
                Printf.sprintf "count=%d" (List.length ids)])
        | None -> None)
      | Some _ -> None
      | None -> (
        match string_field "id" with
        | Some id ->
          with_status
            ["action=\"remove\""; "id=" ^ summary_argument id; "count=1"]
        | None -> None))
    | Some _ | None -> None)
  | "memory_search" -> (
    match string_field "query" with
    | Some query ->
      let limit = match int_summary_field "limit" arguments with Some value -> value | None -> 5 in
      with_status
        ["query=" ^ summary_argument query; Printf.sprintf "limit=%d" limit;
         Printf.sprintf "results=%d" (output_line_count output)]
    | None -> None)
  | "session_list" ->
    with_status [Printf.sprintf "sessions=%d" (output_line_count output)]
  | "session_search" -> (
    match string_field "query" with
    | Some query ->
      let limit = match int_summary_field "limit" arguments with Some value -> value | None -> 5 in
      with_status
        ["query=" ^ summary_argument query; Printf.sprintf "limit=%d" limit;
         Printf.sprintf "results=%d" (output_line_count output)]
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
      with_status
        (fields @ [Printf.sprintf "bytes=%d" (String.length output.Tool.stdout)])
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
    with_status ["keep_user_turns=" ^ keep_user_turns])
  | "shell" -> (
    match string_field "command" with
    | Some command -> with_status ["command=" ^ summary_argument command]
    | None -> None)
  | "read_file" -> (
    match string_field "path" with
    | Some path ->
      let fields =
        ["path=" ^ summary_argument path;
         Printf.sprintf "bytes=%d" (String.length output.Tool.stdout)]
      in
      with_status
        (if output.Tool.truncated then fields @ ["truncated=true"] else fields)
    | None -> None)
  | "view_image" -> (
    match string_field "path" with
    | Some path -> with_status ["path=" ^ summary_argument path]
    | None -> None)
  | "write_file" -> (
    match string_field "path", string_field "content" with
    | Some path, Some content ->
      with_status
        ["path=" ^ summary_argument path;
         Printf.sprintf "bytes=%d" (String.length content)]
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
      let fields =
        ["path=" ^ summary_argument path]
        @ (if replace_all then ["replaceAll=true"] else [])
        @ (match lint with
           | Some lint -> ["lint=" ^ summary_argument lint]
           | None -> [])
        @ (match replaced_occurrences path output.Tool.stdout with
           | Some count -> [Printf.sprintf "replaced=%d" count]
           | None -> [])
      in
      with_status fields
    | _ -> None)
  | "search_files" -> (
    match string_field "pattern" with
    | Some pattern ->
      let path =
        match string_field "path" with Some path -> path | None -> "."
      in
      with_status
        ["pattern=" ^ summary_argument pattern; "path=" ^ summary_argument path]
    | None -> None)
  | "web_search" -> (
    match collection_or_single "queries" "query" arguments with
    | Some (values, multiple) ->
      with_status (collection_fields "query" "queries" values multiple)
    | None -> None)
  | "fetch_content" -> (
    match Util.field "responseId" arguments with
    | Some (`String id) -> with_status ["responseId=" ^ summary_argument id]
    | Some _ -> None
    | None -> (
      match collection_or_single "urls" "url" arguments with
      | Some (values, multiple) ->
        with_status (collection_fields "url" "urls" values multiple)
      | None -> None))
  | "skill_list" ->
    with_status [Printf.sprintf "count=%d" (catalogue_entry_count output.Tool.stdout)]
  | "skill_read" -> (
    match string_field "name" with
    | Some name -> (
      match Util.field "path" arguments with
      | None ->
        with_status
          ["name=" ^ summary_argument name; "path=" ^ summary_argument "SKILL.md"]
      | Some (`String path) ->
        with_status
          ["name=" ^ summary_argument name; "path=" ^ summary_argument path]
      | Some _ -> None)
    | None -> None)
  | "subagent" -> (
    let legacy extra =
      match Util.field "tasks" arguments with
      | Some (`List tasks) ->
        if List.for_all (function `String _ -> true | _ -> false) tasks then
          with_status
            (Printf.sprintf "tasks=%d" (List.length tasks)
             :: (extra @ subagent_tools_summary arguments
                 @ subagent_timeout_summary arguments
                 @ Subagent_depth.summary_fields ()
                 @ subagent_selection_summary arguments))
        else None
      | _ -> None
    in
    match Util.string_field "action" arguments with
    | None -> legacy []
    | Some "run" -> legacy ["action=\"run\""]
    | Some action
      when List.mem action ["start"; "status"; "steer"; "cancel"] ->
      let fields = ["action=" ^ summary_argument action] in
      let fields =
        match string_field "id" with
        | Some id -> fields @ ["id=" ^ summary_argument id]
        | None -> fields
      in
      let fields =
        match subagent_output_status output with
        | Some status -> fields @ [status]
        | None -> fields
      in
      let fields =
        match Util.field "tasks" arguments with
        | Some (`List tasks)
          when List.for_all (function `String _ -> true | _ -> false) tasks ->
          fields @ [Printf.sprintf "tasks=%d" (List.length tasks)]
        | _ -> fields
      in
      with_status fields
    | Some _ -> None)
  | _ -> None

let append_message_with_thinking store ~id ~role ~text ~thinking =
  store.Store.append_message_with_thinking_unlocked ~id ~role ~text ~thinking

let append_turn_with_thinking store ~id ~prompt ~reply ~thinking =
  store.Store.append_turn_with_thinking_unlocked ~id ~prompt ~reply ~thinking

let append_turn_content_with_thinking store ~id ~prompt ~reply ~thinking =
  store.Store.append_turn_content_with_thinking_unlocked ~id ~prompt ~reply ~thinking

let append_tool_call_with_thinking store ~id ~text ~calls ~thinking =
  store.Store.append_tool_call_with_thinking_unlocked ~id ~text ~calls ~thinking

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

let maybe_auto_compact ~store ~model ~id ~settings ~session ~estimate_messages
    ~before_message_count ~last_prompt_tokens ~auto_compact_attempted
    ~on_context_compacted =
  match settings.enabled, (model.Model.config).Model.context_window,
        !auto_compact_attempted with
  | true, Some context_window, false ->
    let estimated = estimate_tokens estimate_messages in
    let usage =
      match !last_prompt_tokens with
      | Some value -> max value estimated
      | None -> estimated
    in
    let threshold =
      (float_of_int context_window *. float_of_int settings.percent) /. 100.
    in
    if float_of_int usage < threshold then Ok (session, false)
    else
      (match Compaction.plan session ~keep_user_turns:settings.keep_user_turns with
       | Error error when Compaction.is_nothing_to_compact error -> Ok (session, false)
       | Error error -> Error error
       | Ok _ -> (
         match
           store.Store.compact_auto_unlocked ~id
             ~keep_user_turns:settings.keep_user_turns
         with
         | Error error when Compaction.is_nothing_to_compact error -> Ok (session, false)
         | Error error -> Error error
         | Ok entry_id ->
           auto_compact_attempted := true;
           last_prompt_tokens := None;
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

let make_user_message text =
  { Context.role = "user"; content = `String text;
    tool_call_id = None; tool_name = None; tool_calls = []; details = None;
    thinking = None }

let prepare_chat_messages ~system_prompt ~model ~store ~id ~prompt ~settings
    ~on_context_compacted =
  let* session = store.Store.read ~id in
  let* durable_messages = Context.messages session in
  let user_message = make_user_message prompt in
  let estimate_messages =
    with_system_prompt system_prompt (durable_messages @ [user_message])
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
      ~auto_compact_attempted ~on_context_compacted
  in
  let* durable_messages =
    if compacted then Context.messages session else Ok durable_messages
  in
  let messages = with_system_prompt system_prompt (durable_messages @ [user_message]) in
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
        prepare_chat_messages ~system_prompt ~model ~store ~id ~prompt ~settings
          ~on_context_compacted:(fun _ -> ())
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
      let* messages =
        prepare_chat_messages ~system_prompt ~model ~store ~id ~prompt ~settings
          ~on_context_compacted:(fun _ -> ())
      in
      let* response =
        model.Model.complete_detailed ~on_text_delta:(fun _ -> ()) ~messages ~tools:[]
      in
      let* _ =
        append_turn_with_thinking store ~id ~prompt ~reply:response.Model.text
          ~thinking:response.Model.thinking
      in
      let* _ =
        store.append_usage_with_metadata_unlocked ~id ~model_calls:1
          ~usage:response.Model.usage ~metadata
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

let compact_context_result ~store ~id ~call =
  match compact_context_keep_user_turns call with
  | Error error ->
    Ok
      (compact_context_error error,
       Some (`Assoc ["error", `String error]), None)
  | Ok keep_user_turns -> (
    let result =
      let* before_session = store.Store.read ~id in
      let* before_messages = Context.messages before_session in
      match store.Store.compact_auto_unlocked ~id ~keep_user_turns with
      | Error error when Compaction.is_nothing_to_compact error -> Ok None
      | Error error -> Error error
      | Ok entry_id ->
        let* after_session = store.Store.read ~id in
        let* after_messages = Context.messages after_session in
        Ok
          (Some
             (entry_id, List.length before_messages, List.length after_messages))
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
  | Some attachment ->
    let* () =
      Project.validate_session_dir attachment ~session_dir:store.Store.session_dir
    in
    let exclude =
      try
        let session_dir = Unix.realpath store.Store.session_dir in
        if Project.path_within attachment.Project.directory session_dir then
          Some session_dir
        else None
      with Unix.Unix_error _ | Sys_error _ -> None
    in
    Ok (attachment.Project.directory, exclude)
  | None -> (
    try
      let session_dir = Unix.realpath store.Store.session_dir in
      let workspace = Unix.realpath (Filename.concat session_dir (id ^ ".workspace")) in
      if Filename.dirname workspace <> session_dir
         || Filename.basename workspace <> id ^ ".workspace" then
        Error "workspace escapes the session directory"
      else Ok (workspace, None)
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
      | Ok (root, exclude) -> (
        match Image.load_path ?exclude ~root ~relative_only:true path with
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
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id
    ~prompt_content ~max_turns ~drain_queues =
  let* settings = auto_compact_settings () in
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
      let auto_compact_attempted = ref false in
      let last_prompt_tokens = ref None in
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
      let rec run_calls = function
        | [] -> Ok ()
        | call :: rest -> (
          let* () = cancellation_check () in
          let viewed_image_content = ref None in
          let output_details =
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
              compact_context_result ~store ~id ~call
            else if call.Model.name = "view_image" && tool_allowed tools call.Model.name then (
              let output, content = view_image_intercept ~store ~model ~id call in
              viewed_image_content := content;
              Ok (output, None, None))
            else
              Ok
                (match
                   tools.execute_detailed ~provider_model ~models_path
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
          let summary = tool_result_summary call output in
          match
            store.append_tool_result_with_details_unlocked ~id
              ~tool_call_id:call.Model.id ~tool_name:call.Model.name
              ~text:(tools.output_text output)
              ~is_error:(output.Tool.exit_code <> 0) ~details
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
            run_calls rest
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
          if first then last_prompt_tokens := last_prompt_tokens_from_session session;
          let* durable_messages = Context.messages session in
          let estimate_messages =
            let messages =
              if first then durable_messages @ [user_message] else durable_messages
            in
            with_system_prompt system_prompt messages
          in
          let* () =
            Image.validate_request
              ~supports_images:model.Model.config.Model.supports_images
              (List.map
                 (fun message -> message.Context.role, message.Context.content)
                 estimate_messages)
          in
          let* session, compacted =
            maybe_auto_compact ~store ~model ~id ~settings ~session
              ~estimate_messages ~before_message_count:(List.length durable_messages)
              ~last_prompt_tokens ~auto_compact_attempted
              ~on_context_compacted:note_compaction
          in
          let* durable_messages =
            if compacted then Context.messages session else Ok durable_messages
          in
          let messages =
            if first then durable_messages @ [user_message] else durable_messages
          in
          let messages = with_system_prompt system_prompt messages in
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
          last_prompt_tokens := response.Model.usage.Model.prompt_tokens;
          model_calls := !model_calls + 1;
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
                  call.Model.id, call.Model.name, call.Model.arguments)
                response.Model.tool_calls
            in
            let* _ =
              append_tool_call_with_thinking store ~id
                ~text:response.Model.text ~calls ~thinking:response.Model.thinking
            in
            let* () = run_calls response.Model.tool_calls in
            let* _ = drain_queues ~final_turn:false false in
            loop false (remaining - 1))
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
    ~id ~prompt_content:(`String prompt) ~max_turns ~drain_queues:no_queue_drain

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
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id
    ~prompt_content:(`String prompt) ~max_turns ~drain_queues:no_queue_drain

let run_tools_with_thinking_and_compaction_callbacks_content
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id
    ~prompt_content ~max_turns =
  run_tools_with_system_prompt_and_metadata_impl ~use_thinking_callback:true
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id
    ~prompt_content ~max_turns ~drain_queues:no_queue_drain

let run_tools_with_thinking_and_compaction_callbacks_content_and_queue_drain
    ~drain_queues ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata
    ~model ~store ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result
    ~id ~prompt_content ~max_turns =
  run_tools_with_system_prompt_and_metadata_impl ~use_thinking_callback:true
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~metadata ~model ~store
    ~tools ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id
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
