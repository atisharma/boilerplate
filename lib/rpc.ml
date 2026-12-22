let ( let* ) = Result.bind



let write_record record =
  try
    print_string (Yojson.Basic.to_string record);
    print_newline ();
    flush stdout;
    Ok ()
  with exn -> Error (Printexc.to_string exn)

let with_id id fields =
  match id with
  | Some id -> ("id", `String id) :: fields
  | None -> fields

let response id command success data =
  let fields =
    ["type", `String "response"; "command", `String command; "success", `Bool success]
    @ (match data with
       | `Data data -> ["data", data]
       | `Error error -> ["error", `String error])
  in
  write_record (`Assoc (with_id id fields))

let event record = write_record record

let tool_result_event ?summary call_id tool_name details =
  let fields =
    ["type", `String "tool_result"; "toolCallId", `String call_id;
     "toolName", `String tool_name]
  in
  let fields =
    match details with
    | Some details -> fields @ ["details", details]
    | None -> fields
  in
  match summary with
  | Some summary -> `Assoc (fields @ ["summary", `String summary])
  | None -> `Assoc fields

let thinking_update_event text =
  `Assoc ["type", `String "thinking_update"; "text", `String text]

let context_compacted_event ~entry_id ~keep_user_turns ~before_messages ~after_messages =
  `Assoc
    ["type", `String "context_compacted"; "entryId", `String entry_id;
     "keepUserTurns", `Int keep_user_turns;
     "beforeMessages", `Int before_messages; "afterMessages", `Int after_messages]

let message_json (message : Context.message) =
  let fields =
    ["role", `String message.Context.role; "content", message.Context.content]
  in
  let fields =
    match message.Context.thinking with
    | Some thinking when message.Context.role = "assistant" && thinking <> "" ->
      fields @ ["reasoning_content", `String thinking]
    | _ -> fields
  in
  match message.Context.details with
  | Some details -> `Assoc (fields @ ["details", details])
  | None -> `Assoc fields

let usage_parser_json json =
  match json with
  | `Assoc fields ->
    let aliases =
      List.filter_map
        (fun (durable_name, provider_name) ->
          match List.assoc_opt durable_name fields with
          | Some value -> Some (provider_name, value)
          | None -> None)
        ["promptTokens", "prompt_tokens";
         "completionTokens", "completion_tokens";
         "totalTokens", "total_tokens";
         "cachedPromptTokens", "prompt_cache_hit_tokens";
         "cacheCreationTokens", "cache_creation_input_tokens"]
    in
    `Assoc (fields @ aliases)
  | _ -> json

let optional_int_json value =
  `Int (match value with Some number -> number | None -> 0)

let usage_metrics entries =
  let model_calls, usage, usage_records =
    List.fold_left
      (fun (model_calls, usage, usage_records) entry ->
        if entry.Session.kind <> "usage" then
          model_calls, usage, usage_records
        else
          let json = Session.json entry in
          let calls =
            match Util.field "modelCalls" json with
            | Some (`Int calls) -> calls
            | _ -> 0
          in
          let entry_usage =
            match Util.field "usage" json with
            | Some usage -> Model.usage_of_json (usage_parser_json usage)
            | None -> Model.empty_usage
          in
          model_calls + calls, Model.add_usage usage entry_usage,
          usage_records + 1)
      (0, Model.empty_usage, 0) entries
  in
  let prompt_tokens = usage.Model.prompt_tokens in
  let completion_tokens = usage.Model.completion_tokens in
  let total_tokens =
    match usage.Model.total_tokens, prompt_tokens, completion_tokens with
    | Some total, _, _ -> total
    | None, Some prompt, Some completion -> prompt + completion
    | None, _, _ -> 0
  in
  let cache_hit_rate =
    match usage.Model.cached_prompt_tokens, prompt_tokens with
    | Some cached, Some prompt when prompt > 0 ->
      `Float (float cached /. float prompt)
    | _ -> `Null
  in
  model_calls, usage, usage_records, total_tokens, cache_hit_rate

let legacy_metadata provider_model profile thinking =
  match String.index_opt provider_model '/' with
  | Some index ->
    let provider = String.sub provider_model 0 index in
    let model_id =
      String.sub provider_model (index + 1)
        (String.length provider_model - index - 1)
    in
    if provider = "" || model_id = "" then None
    else
      Some
        { Model_profile.provider; model_id; profile; thinking =
            (match thinking with Some level -> level | None -> "off") }
  | None -> None

let last_usage_metadata entries =
  List.fold_left
    (fun last entry ->
      if entry.Session.kind <> "usage" then last
      else
        match Util.field "model" (Session.json entry) with
        | Some json -> (
          match Model_profile.metadata_of_json json with
          | Some metadata -> Some metadata
          | None -> last)
        | None -> last)
    None entries

let source_details_json sources =
  `List
    (List.map
       (fun source ->
         let fields = ["kind", `String source.Prompt_runtime.kind] in
         match source.Prompt_runtime.path with
         | Some path -> `Assoc (fields @ ["path", `String path])
         | None -> `Assoc fields)
       sources)

let handle_get_state ~session_dir ~id ~provider_model ~profile ~thinking ~current_metadata
    ~system_prompt_sources ~prompt_active command =
  let* session = Store.read ~session_dir ~id in
  let session_file = Store.session_path session_dir id in
  let current_metadata =
    match current_metadata with
    | Some metadata -> Some metadata
    | None -> legacy_metadata provider_model profile thinking
  in
  let provider, model_id =
    match current_metadata with
    | Some metadata -> metadata.Model_profile.provider, metadata.model_id
    | None -> "unknown", "unknown"
  in
  let current_profile =
    match current_metadata with
    | Some metadata -> metadata.Model_profile.profile
    | None -> profile
  in
  let current_thinking =
    match current_metadata with
    | Some metadata -> metadata.Model_profile.thinking
    | None -> (match thinking with Some level -> level | None -> "off")
  in
  let model_calls, usage, usage_records, total_tokens, cache_hit_rate =
    usage_metrics session.Session.entries
  in
  let last_model = last_usage_metadata session.Session.entries in
  let* messages = Context.messages session in
  let context_messages = List.length messages in
  let data =
    `Assoc
      ["sessionId", `String id; "sessionFile", `String session_file;
       "systemPromptSource",
       `String (Prompt_runtime.source_summary system_prompt_sources);
       "systemPromptDetails", source_details_json system_prompt_sources;
       "model",
       `Assoc
         ["provider", `String provider; "modelId", `String model_id;
          "profile",
          (match current_profile with Some name -> `String name | None -> `Null);
          "thinking", `String current_thinking];
       "profile",
       (match current_profile with Some name -> `String name | None -> `Null);
       "thinking", `String current_thinking;
       "lastModel",
       (match last_model with
        | Some metadata -> Model_profile.metadata_to_json metadata
        | None -> `Null);
       "isStreaming", `Bool !prompt_active; "tokenStreaming", `Bool true;
       "modelCalls", `Int model_calls;
       "promptTokens", optional_int_json usage.Model.prompt_tokens;
       "completionTokens", optional_int_json usage.Model.completion_tokens;
       "totalTokens", `Int total_tokens;
       "cachedPromptTokens", optional_int_json usage.Model.cached_prompt_tokens;
       "cacheCreationTokens", optional_int_json usage.Model.cache_creation_tokens;
       "cacheHitRate", cache_hit_rate;
       "contextMessages", `Int context_messages;
       "sessionEntries", `Int (List.length session.Session.entries);
       "usageRecords", `Int usage_records]
  in
  response (Util.string_field "id" command) "get_state" true (`Data data)

let handle_get_messages ~session_dir ~id command =
  let* session = Store.read ~session_dir ~id in
  let* messages = Context.messages session in
  let data = `Assoc ["messages", `List (List.map message_json messages)] in
  response (Util.string_field "id" command) "get_messages" true (`Data data)

let migrate_first_error =
  "version 1 sessions must be migrated with import-pi before mutation"

let ensure_mutable session =
  if Session.header_version session = 1 then Error migrate_first_error else Ok ()

let handle_prompt ~system_prompt ~session_dir ~id ~provider_model ~models_path ~profile
    ~thinking ~prompt_active command =
  let* session = Store.read ~session_dir ~id in
  let* () = ensure_mutable session in
  let* message =
    match Util.string_field "message" command with
    | Some message -> Ok message
    | None -> Error "prompt command requires a message string"
  in
  let settled = ref false in
  let started = ref false in
  let settle aborted error =
    if not !settled then (
      settled := true;
      let fields =
        ["type", `String "agent_settled"; "aborted", `Bool aborted]
        @ (match error with
           | Some error -> ["error", `String error]
           | None -> [])
      in
      event (`Assoc fields)
    ) else Ok ()
  in
  Fun.protect
    ~finally:(fun () ->
      prompt_active := false;
      if !started then (
        if Cancel.cancel_requested () then
          ignore (settle true (Some Cancel.cancellation_message))
        else ignore (settle true (Some "prompt ended without settlement")));
      Cancel.reset_cancel ())
    (fun () ->
      Cancel.reset_cancel ();
      prompt_active := true;
      (* Activation owns one settlement attempt even if a start write fails. *)
      started := true;
      let* () =
        response (Util.string_field "id" command) "prompt" true
          (`Data (`Assoc ["disposition", `String "started"]))
      in
      let* () =
        event
          (`Assoc
            ["type", `String "message_start";
             "message", `Assoc ["role", `String "user"; "content", `String message]])
      in
      try
        let result =
          Runner.run_tools_with_thinking_and_compaction_callbacks_and_system_prompt
            ~system_prompt
            ~profile ~thinking
            ~on_context_compacted:(fun compaction ->
              ignore
                (event
                   (context_compacted_event
                      ~entry_id:compaction.Agent_loop.entry_id
                      ~keep_user_turns:compaction.Agent_loop.keep_user_turns
                      ~before_messages:compaction.Agent_loop.before_messages
                      ~after_messages:compaction.Agent_loop.after_messages)))
            ~on_thinking_delta:(fun delta ->
              if delta <> "" then ignore (event (thinking_update_event delta)))
            ~on_text_delta:(fun delta ->
              ignore
                (event
                   (`Assoc
                     ["type", `String "message_update";
                      "message",
                      `Assoc
                        ["role", `String "assistant";
                         "content",
                         `List [`Assoc ["type", `String "text"; "text", `String delta]]]])))
            ~on_tool_result:(fun (call_id, tool_name, details, summary) ->
              ignore (event (tool_result_event ?summary call_id tool_name details)))
            ~session_dir ~id ~provider_model ~models_path ~prompt:message
        in
        if Cancel.cancel_requested () then
          settle true (Some Cancel.cancellation_message)
        else
          match result with
          | Ok run -> (
            match run.error with
            | Some error -> settle true (Some error)
            | None ->
              let reply =
                match run.reply with
                | Some reply -> reply
                | None -> ""
              in
              let* () =
                event
                  (`Assoc
                    ["type", `String "message_end";
                     "message", `Assoc ["role", `String "assistant";
                                        "content", `List [`Assoc ["type", `String "text"; "text", `String reply]]]])
              in
              if Cancel.cancel_requested () then
                settle true (Some Cancel.cancellation_message)
              else settle false None)
          | Error error -> settle true (Some error)
      with exn ->
        if Cancel.cancel_requested () then
          settle true (Some Cancel.cancellation_message)
        else settle true (Some (Printexc.to_string exn)))

let handle_rollback ~session_dir ~id command =
  let* session = Store.read ~session_dir ~id in
  let* () = ensure_mutable session in
  let* target_id =
    match Util.string_field "targetId" command with
    | Some target_id when target_id <> "" -> Ok target_id
    | _ -> Error "rollback command requires a non-empty targetId string"
  in
  let* entry_id = Store.rollback ~session_dir ~id ~target_id in
  response (Util.string_field "id" command) "rollback" true
    (`Data (`Assoc ["entryId", `String entry_id]))

let handle_context_edit ~session_dir ~id command =
  let* session = Store.read ~session_dir ~id in
  let* () = ensure_mutable session in
  let* target_id =
    match Util.string_field "targetId" command with
    | Some target_id when target_id <> "" -> Ok target_id
    | _ -> Error "context_edit command requires a non-empty targetId string"
  in
  let* replacement =
    match Util.field "replacement" command with
    | None -> Error "context_edit command requires a replacement object or null"
    | Some (`Null as replacement) -> Ok replacement
    | Some (`Assoc fields as replacement) ->
      if List.exists (fun (name, _) -> name = "content") fields then Ok replacement
      else Error "context_edit replacement has no content"
    | Some _ -> Error "context_edit replacement must be an object or null"
  in
  let* entry_id =
    Store.append_context_edit ~session_dir ~id ~target_id ~replacement
  in
  response (Util.string_field "id" command) "context_edit" true
    (`Data (`Assoc ["entryId", `String entry_id]))

let handle_compact ~session_dir ~id command =
  let* session = Store.read ~session_dir ~id in
  let* () = ensure_mutable session in
  let* keep_user_turns =
    match Util.field "keepUserTurns" command with
    | None -> Ok 1
    | Some (`Int value) when value >= 0 -> Ok value
    | Some _ -> Error "compact command requires a non-negative integer keepUserTurns"
  in
  let* entry_id = Store.compact_auto ~session_dir ~id ~keep_user_turns in
  response (Util.string_field "id" command) "compact" true
    (`Data (`Assoc ["entryId", `String entry_id]))

let handle_command ~system_prompt ~system_prompt_sources ~session_dir ~id ~provider_model
    ~models_path ~profile ~thinking ~current_metadata ~prompt_active command =
  match Util.string_field "type" command with
  | Some "get_state" ->
    handle_get_state ~session_dir ~id ~provider_model ~profile ~thinking ~current_metadata
      ~system_prompt_sources ~prompt_active command
  | Some "get_messages" -> handle_get_messages ~session_dir ~id command
  | Some "prompt" ->
    handle_prompt ~system_prompt ~session_dir ~id ~provider_model ~models_path ~profile
      ~thinking ~prompt_active command
  | Some "rollback" -> handle_rollback ~session_dir ~id command
  | Some "context_edit" -> handle_context_edit ~session_dir ~id command
  | Some "compact" -> handle_compact ~session_dir ~id command
  | _ -> response (Util.string_field "id" command) "unknown" false (`Error "unknown command")

let handle_command_safely ~system_prompt ~system_prompt_sources ~session_dir ~id
    ~provider_model ~models_path ~profile ~thinking ~current_metadata ~prompt_active command =
  try
    match handle_command ~system_prompt ~system_prompt_sources ~session_dir ~id
            ~provider_model ~models_path ~profile ~thinking ~current_metadata
            ~prompt_active command with
    | Ok () -> Ok ()
    | Error error ->
      let command_name =
        match Util.string_field "type" command with
        | Some name -> name
        | None -> "unknown"
      in
      response (Util.string_field "id" command) command_name false (`Error error)
  with exn ->
    let command_name =
      match Util.string_field "type" command with
      | Some name -> name
      | None -> "unknown"
    in
    response (Util.string_field "id" command) command_name false
      (`Error (Printexc.to_string exn))

let error_text record =
  match Util.string_field "error" record with
  | Some error -> error
  | None -> "RPC command failed"

let check_response output =
  let rec loop = function
    | [] -> Ok ()
    | line :: rest -> (
      let* record =
        try Ok (Yojson.Basic.from_string line) with Yojson.Json_error message -> Error message
      in
      match Util.field "type" record with
      | Some (`String "response") -> (
        match Util.field "success" record with
        | Some (`Bool false) -> Error (error_text record)
        | _ -> loop rest)
      | Some (`String "agent_settled") -> (
        match Util.field "aborted" record with
        | Some (`Bool true) -> Error (error_text record)
        | _ -> loop rest)
      | _ -> loop rest)
  in
  loop (String.split_on_char '\n' output |> List.filter (fun line -> line <> ""))

let max_rpc_output_bytes = 1_048_576
let output_truncated_marker = "\n[output truncated]"

let read_all_with_callback on_line channel =
  let buffer = Buffer.create 4096 in
  let content_limit = max_rpc_output_bytes - String.length output_truncated_marker in
  let rec drain () =
    try
      let line = input_line channel in
      on_line line;
      drain ()
    with End_of_file -> ()
  in
  let rec loop total =
    if total >= content_limit then (
      Buffer.add_string buffer output_truncated_marker;
      drain ();
      Buffer.contents buffer)
    else
      try
        let line = input_line channel in
        on_line line;
        let remaining = content_limit - total in
        if String.length line + 1 <= remaining then (
          Buffer.add_string buffer line;
          Buffer.add_char buffer '\n';
          loop (total + String.length line + 1)
        ) else (
          Buffer.add_string buffer (String.sub line 0 remaining);
          Buffer.add_string buffer output_truncated_marker;
          drain ();
          Buffer.contents buffer)
      with End_of_file -> Buffer.contents buffer
  in
  loop 0

let read_all channel = read_all_with_callback (fun _ -> ()) channel

type connection = {
  server_out : in_channel;
  server_in : out_channel;
  server_err : in_channel;
  pid : int;
  mutable closed : bool;
  mutable input_closed : bool;
}

let open_connection_with_options ~session_dir ~id ~provider_model ~models_path ~profile
    ~thinking =
  try
    let executable =
      match Sys.getenv_opt "OCAML_AGENT_BIN" with
      | Some path -> path
      | None -> Sys.executable_name
    in
    let provider_arguments =
      if provider_model = "" then [] else ["--provider-model"; provider_model]
    in
    let profile_arguments =
      match profile with Some name -> ["--profile"; name] | None -> []
    in
    let thinking_arguments =
      match thinking with Some level -> ["--thinking"; level] | None -> []
    in
    let arguments =
      Array.of_list
        ([executable; "rpc"; "--session-dir"; session_dir; "--id"; id]
         @ provider_arguments @ profile_arguments @ thinking_arguments
         @ ["--models-path"; models_path])
    in
    let server_out, server_in, server_err =
      Unix.open_process_args_full executable arguments (Unix.environment ())
    in
    let pid = Unix.process_full_pid (server_out, server_in, server_err) in
    Ok
      { server_out; server_in; server_err; pid; closed = false; input_closed = false }
  with exn -> Error (Printexc.to_string exn)

let open_connection ~session_dir ~id ~provider_model ~models_path =
  open_connection_with_options ~session_dir ~id ~provider_model ~models_path ~profile:None
    ~thinking:None

let send_request connection request =
  if connection.closed then Error "RPC connection is closed"
  else
    try
      output_string connection.server_in (Yojson.Basic.to_string request);
      output_char connection.server_in '\n';
      flush connection.server_in;
      Ok ()
    with exn -> Error (Printexc.to_string exn)

let rec read_line connection =
  if connection.closed then Error "RPC connection is closed"
  else
    try Ok (Some (input_line connection.server_out))
    with
    | End_of_file -> Ok None
    | Unix.Unix_error (Unix.EINTR, _, _) -> read_line connection
    | exn -> Error (Printexc.to_string exn)

let close_input connection =
  if connection.input_closed then Ok ()
  else
    try
      close_out connection.server_in;
      connection.input_closed <- true;
      Ok ()
    with exn -> Error (Printexc.to_string exn)

let rec wait_for_process pid =
  try Unix.waitpid [] pid with
  | Unix.Unix_error (Unix.EINTR, _, _) -> wait_for_process pid

let reap_connection connection =
  (try close_in connection.server_out with _ -> ());
  (try close_in connection.server_err with _ -> ());
  (try close_out connection.server_in with _ -> ());
  connection.input_closed <- true;
  try
    let _, status = wait_for_process connection.pid in
    connection.closed <- true;
    Ok status
  with exn ->
    connection.closed <- true;
    Error (Printexc.to_string exn)

let close_connection connection =
  if connection.closed then Ok ()
  else
    let input_result = close_input connection in
    let output_result =
      try
        ignore (read_all connection.server_out);
        Ok ()
      with exn -> Error (Printexc.to_string exn)
    in
    let errors_result =
      try
        ignore (read_all connection.server_err);
        Ok ()
      with exn -> Error (Printexc.to_string exn)
    in
    let local_error =
      match input_result, output_result, errors_result with
      | Error error, _, _ | _, Error error, _ | _, _, Error error -> Some error
      | Ok (), Ok (), Ok () -> None
    in
    match reap_connection connection with
    | Error error -> Error error
    | Ok (Unix.WEXITED 0) -> (
      match local_error with
      | Some error -> Error error
      | None -> Ok ())
    | Ok _ -> (
      match local_error with
      | Some error -> Error error
      | None -> Error "RPC server exited with a non-zero status")

let client_with_callback_and_options ~on_line ~session_dir ~id ~provider_model ~models_path
    ~profile ~thinking ~prompt =
  match open_connection_with_options ~session_dir ~id ~provider_model ~models_path ~profile
          ~thinking with
  | Error error -> Error error
  | Ok connection ->
    let command =
      `Assoc ["id", `String "prompt-1"; "type", `String "prompt";
              "message", `String prompt]
    in
    (match send_request connection command with
     | Error error ->
       ignore (close_connection connection);
       Error error
     | Ok () -> (
       match close_input connection with
       | Error error ->
         ignore (close_connection connection);
         Error error
       | Ok () -> (
         try
           let output = read_all_with_callback on_line connection.server_out in
           let errors = read_all connection.server_err in
           (match reap_connection connection with
            | Error error -> Error error
            | Ok (Unix.WEXITED 0) -> (
              match check_response output with
              | Ok () -> Ok output
              | Error error -> Error error)
            | Ok _ -> Error (if output = "" then errors else output ^ errors))
         with exn ->
           ignore (close_connection connection);
           Error (Printexc.to_string exn))))

let client_with_callback ~on_line ~session_dir ~id ~provider_model ~models_path ~prompt =
  client_with_callback_and_options ~on_line ~session_dir ~id ~provider_model ~models_path
    ~profile:None ~thinking:None ~prompt

let client ~session_dir ~id ~provider_model ~models_path ~prompt =
  client_with_callback ~on_line:(fun _ -> ()) ~session_dir ~id ~provider_model
    ~models_path ~prompt

let serve_with_options_and_system_prompt_and_sources ~system_prompt
    ~system_prompt_sources ~session_dir ~id ~provider_model ~models_path ~profile
    ~thinking =
  let configured_default =
    match Sys.getenv_opt "OCAML_AGENT_PROFILE" with
    | Some name when name <> "" -> true
    | _ -> false
  in
  let* current_metadata =
    if provider_model = "" || profile <> None || thinking <> None || configured_default then
      let* loaded =
        Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
      in
      Ok (Some loaded.Model.effective.metadata)
    else Ok (legacy_metadata provider_model None None)
  in
  (* Invalid ids keep their per-command errors; only valid absent sessions are
     created at startup. *)
  let* () =
    if not (Store.valid_id id)
       || Sys.file_exists (Store.session_path session_dir id)
    then Ok ()
    else
      let* _ = Store.create ~session_dir ~id ~cwd:(Sys.getcwd ()) in
      Ok ()
  in
  let prompt_active = ref false in
  let previous_sigint =
    Sys.signal Sys.sigint
      (Sys.Signal_handle (fun _ ->
         if !prompt_active then Cancel.request_cancel ()))
  in
  let rec read_input () =
    try input_line stdin
    with Unix.Unix_error (Unix.EINTR, _, _) -> read_input ()
  in
  let rec loop () =
    try
      let line = read_input () in
      match Yojson.Basic.from_string line with
      | exception Yojson.Json_error message ->
        ignore (response None "parse" false (`Error message));
        loop ()
      | command ->
        ignore
          (handle_command_safely ~system_prompt ~system_prompt_sources ~session_dir ~id
             ~provider_model ~models_path ~profile ~thinking ~current_metadata
             ~prompt_active command);
        loop ()
    with
    | End_of_file -> Ok ()
    | exn -> Error (Printexc.to_string exn)
  in
  Fun.protect
    ~finally:(fun () ->
      Cancel.reset_cancel ();
      Sys.set_signal Sys.sigint previous_sigint)
    (fun () -> loop ())

let serve_with_options_and_system_prompt ~system_prompt ~session_dir ~id ~provider_model
    ~models_path ~profile ~thinking =
  serve_with_options_and_system_prompt_and_sources ~system_prompt
    ~system_prompt_sources:[Prompt_runtime.source "injected" None]
    ~session_dir ~id ~provider_model ~models_path ~profile ~thinking

let serve_with_options ~session_dir ~id ~provider_model ~models_path ~profile ~thinking =
  let* loaded = Prompt_runtime.load_detailed () in
  serve_with_options_and_system_prompt_and_sources ~system_prompt:loaded.prompt
    ~system_prompt_sources:loaded.sources ~session_dir ~id ~provider_model
    ~models_path ~profile ~thinking

let serve_with_system_prompt ~system_prompt ~session_dir ~id ~provider_model ~models_path =
  serve_with_options_and_system_prompt ~system_prompt ~session_dir ~id ~provider_model
    ~models_path ~profile:None ~thinking:None

let serve ~session_dir ~id ~provider_model ~models_path =
  serve_with_options ~session_dir ~id ~provider_model ~models_path ~profile:None
    ~thinking:None
