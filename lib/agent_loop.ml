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

let tool_result_summary (call : Model.tool_call) (output : Tool.output) =
  let arguments = call.Model.arguments in
  let with_status fields =
    Some
      (String.concat " "
         (call.Model.name :: (fields @ [summary_status output])))
  in
  let string_field name = Util.string_field name arguments in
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
  | "scratchpad" -> (
    match string_field "action" with
    | Some action -> with_status ["action=" ^ summary_argument action]
    | None -> None)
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
    match collection_or_single "urls" "url" arguments with
    | Some (values, multiple) ->
      with_status (collection_fields "url" "urls" values multiple)
    | None -> None)
  | "get_search_results" -> (
    match string_field "searchId" with
    | Some id -> with_status ["searchId=" ^ summary_argument id]
    | None -> None)
  | "get_search_content" -> (
    match string_field "responseId" with
    | Some id -> with_status ["responseId=" ^ summary_argument id]
    | None -> None)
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
    match Util.field "tasks" arguments with
    | Some (`List tasks) ->
      if List.for_all (function `String _ -> true | _ -> false) tasks then
        with_status
          (Printf.sprintf "tasks=%d" (List.length tasks)
           :: (subagent_tools_summary arguments @ Subagent_depth.summary_fields ()
               @ subagent_selection_summary arguments))
      else None
    | _ -> None)
  | _ -> None

let with_system_prompt system_prompt messages =
  let messages =
    List.filter (fun message -> message.Context.role <> "system") messages
  in
  if system_prompt = "" then messages
  else
    let system_message =
      { Context.role = "system"; content = `String system_prompt;
        tool_call_id = None; tool_name = None; tool_calls = []; details = None }
    in
    system_message :: messages

let run_chat_with_system_prompt ~system_prompt ~model ~store ~id ~prompt =
  Store.with_capability_run_lock store ~id (fun () ->
      let* session = store.read ~id in
      let* messages = Context.messages session in
      let user_message =
        { Context.role = "user"; content = `String prompt;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None }
      in
      let messages = with_system_prompt system_prompt (messages @ [user_message]) in
      let* reply = model.Model.complete ~messages in
      let* _ = store.append_turn_unlocked ~id ~prompt ~reply in
      Ok reply)

let run_chat ~model ~store ~id ~prompt =
  run_chat_with_system_prompt ~system_prompt:"" ~model ~store ~id ~prompt

let run_chat_with_system_prompt_and_metadata ~system_prompt ~metadata ~model ~store ~id
    ~prompt =
  Store.with_capability_run_lock store ~id (fun () ->
      let* session = store.read ~id in
      let* messages = Context.messages session in
      let user_message =
        { Context.role = "user"; content = `String prompt;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None }
      in
      let messages = with_system_prompt system_prompt (messages @ [user_message]) in
      let* response =
        model.Model.complete_detailed ~on_text_delta:(fun _ -> ()) ~messages ~tools:[]
      in
      let* _ = store.append_turn_unlocked ~id ~prompt ~reply:response.Model.text in
      let* _ =
        store.append_usage_with_metadata_unlocked ~id ~model_calls:1
          ~usage:response.Model.usage ~metadata
      in
      Ok response.Model.text)

let run_chat_with_metadata ~metadata ~model ~store ~id ~prompt =
  run_chat_with_system_prompt_and_metadata ~system_prompt:"" ~metadata ~model ~store ~id
    ~prompt

let run_tools_with_system_prompt_and_metadata ~system_prompt ~metadata ~model ~store ~tools
    ~provider_model ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns =
  Store.with_capability_run_lock store ~id (fun () ->
      let user_message =
        { Context.role = "user"; content = `String prompt;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None }
      in
      let tool_results = ref [] in
      let usage = ref Model.empty_usage in
      let model_calls = ref 0 in
      let current_run reply error =
        { reply; tool_results = List.rev !tool_results; error;
          usage = !usage; model_calls = !model_calls }
      in
      let rec run_calls = function
        | [] -> Ok ()
        | call :: rest -> (
          let output, details =
            match
              tools.execute_detailed ~provider_model ~models_path
                ~session_dir:store.Store.session_dir ~id ~call
            with
            | Ok (output, details) -> output, details
            | Error error ->
              { Tool.stdout = ""; stderr = error; exit_code = 125;
                truncated = false }, None
          in
          tool_results := (call.Model.id, call.Model.name, details) :: !tool_results;
          let summary = tool_result_summary call output in
          match
            store.append_tool_result_with_details_unlocked ~id
              ~tool_call_id:call.Model.id ~tool_name:call.Model.name
              ~text:(tools.output_text output)
              ~is_error:(output.Tool.exit_code <> 0) ~details
          with
          | Ok _ ->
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
          let* session = store.read ~id in
          let* messages = Context.messages session in
          let messages = if first then messages @ [user_message] else messages in
          let messages = with_system_prompt system_prompt messages in
          let* response =
            model.Model.complete_detailed ~on_text_delta ~messages
              ~tools:tools.schemas
          in
          usage := Model.add_usage !usage response.Model.usage;
          model_calls := !model_calls + 1;
          if response.Model.tool_calls = [] then (
            if first then (
              let* _ =
                store.append_turn_unlocked ~id ~prompt ~reply:response.Model.text
              in
              Ok (current_run (Some response.Model.text) None))
            else (
              let* _ =
                store.append_message_unlocked ~id ~role:"assistant"
                  ~text:response.Model.text
              in
              Ok (current_run (Some response.Model.text) None)))
          else if remaining <= 1 then
            Error (Printf.sprintf "tool loop exceeded %d model turns" max_turns)
          else (
            let* () =
              if first then (
                let* _ =
                  store.append_message_unlocked ~id ~role:"user" ~text:prompt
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
              store.append_tool_call_unlocked ~id
                ~text:response.Model.text ~calls
            in
            let* () = run_calls response.Model.tool_calls in
            loop false (remaining - 1))
      in
      let run =
        match loop true max_turns with
        | Ok run -> run
        | Error error -> current_run None (Some error)
      in
      if !model_calls = 0 then Ok run
      else
        match
          (match metadata with
           | Some metadata ->
             store.append_usage_with_metadata_unlocked ~id ~model_calls:!model_calls
               ~usage:!usage ~metadata
           | None -> store.append_usage_unlocked ~id ~model_calls:!model_calls ~usage:!usage)
        with
        | Ok _ -> Ok run
        | Error error ->
          let usage_error =
            Printf.sprintf "failed to append usage record: %s" error
          in
          let error =
            match run.error with
            | None -> usage_error
            | Some previous -> previous ^ "; " ^ usage_error
          in
          Ok { run with reply = None; error = Some error })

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
