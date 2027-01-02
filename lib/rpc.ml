let ( let* ) = Result.bind


let output_mutex = Mutex.create ()

type queued_message = Steering.message = {
  message : string;
  content : Yojson.Basic.t;
}

type queue_kind = Steering.kind = Steering | Follow_up

type server_state = {
  mutex : Mutex.t;
  mutable prompt_active : bool;
  queues : Steering.t;
  mutable worker : Thread.t option;
  active_signal : bool Atomic.t;
}

type server = {
  system_prompt : string;
  system_prompt_sources : Prompt_runtime.source list;
  session_dir : string;
  id : string;
  provider_model : string;
  models_path : string;
  profile : string option;
  thinking : string option;
  current_metadata : Model_profile.metadata option;
  context_window : int option;
  state : server_state;
}

let with_state state f =
  Mutex.lock state.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock state.mutex) f

let state_snapshot state =
  with_state state (fun () ->
      let steering, follow_up = Steering.snapshot state.queues in
      state.prompt_active, steering, follow_up)

let set_prompt_active state active =
  with_state state (fun () ->
      state.prompt_active <- active;
      Steering.set_accepting state.queues active;
      Atomic.set state.active_signal active)

let write_record record =
  Mutex.lock output_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock output_mutex)
    (fun () ->
      try
        print_string (Yojson.Basic.to_string record);
        print_newline ();
        flush stdout;
        Ok ()
      with exn -> Error (Printexc.to_string exn))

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

exception Response_write_failed of string

let command_response id command success data =
  match response id command success data with
  | Ok () -> Ok ()
  | Error error -> raise (Response_write_failed error)

let event record = write_record record

let timeout_capable_display_tool = function
  | "shell" | "read_file" | "write_file" | "search_files" | "subagent" -> true
  | _ -> false

let tool_call_start_event ?started_at call_id tool_name summary =
  let fields =
    ["type", `String "tool_call_start"; "toolCallId", `String call_id;
     "toolName", `String tool_name; "summary", `String summary]
  in
  let fields =
    match started_at with
    | Some started_at when timeout_capable_display_tool tool_name ->
        fields @ ["startedAt", `Float started_at]
    | _ -> fields
  in
  `Assoc fields

let subagent_count_event count =
  `Assoc ["type", `String "subagent_count"; "active", `Int count]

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

let request_error_event message =
  `Assoc ["type", `String "request_error"; "error", `String message]

let context_compacted_event ~entry_id ~keep_user_turns ~before_messages ~after_messages =
  `Assoc
    ["type", `String "context_compacted"; "entryId", `String entry_id;
     "keepUserTurns", `Int keep_user_turns;
     "beforeMessages", `Int before_messages; "afterMessages", `Int after_messages]

let message_json (message : Context.message) =
  let fields =
    ["role", `String message.Context.role;
     "content", Content.display_content message.Context.content]
  in
  let fields =
    match message.Context.tool_call_id with
    | Some id -> fields @ ["toolCallId", `String id]
    | None -> fields
  in
  let fields =
    match message.Context.tool_name with
    | Some name -> fields @ ["toolName", `String name]
    | None -> fields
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

let replay_tool_call json =
  match
    Util.string_field "id" json, Util.string_field "name" json,
    Util.field "arguments" json
  with
  | Some id, Some name, Some arguments ->
      Some { Model.argument_error = None; Model.id = id; name; arguments }
  | _ -> None

let replay_details_summary details =
  let valid = function
    | Some (`String summary) when String.trim summary <> "" -> Some summary
    | _ -> None
  in
  match details with
  | Some (`Assoc fields) -> (
      match valid (List.assoc_opt "replaySummary" fields) with
      | Some _ as summary -> summary
      | None -> valid (List.assoc_opt "summary" fields))
  | _ -> None

let with_replay_summary message summary =
  let details =
    match message.Context.details with
    | Some (`Assoc fields) ->
        let fields =
          List.filter (fun (name, _) -> name <> "replaySummary") fields
        in
        Some (`Assoc (fields @ ["replaySummary", `String summary]))
    | None | Some `Null ->
        Some (`Assoc ["replaySummary", `String summary])
    | Some _ -> message.Context.details
  in
  { message with Context.details = details }

let replay_messages messages =
  let calls =
    List.fold_left
      (fun calls message ->
        List.fold_left
          (fun calls json ->
            match replay_tool_call json with
            | Some call -> (call.Model.id, call) :: calls
            | None -> calls)
          calls message.Context.tool_calls)
      [] messages
  in
  List.map
    (fun message ->
      if message.Context.role <> "toolResult" then message
      else
        match replay_details_summary message.Context.details with
        | Some _ -> message
        | None -> (
            match message.Context.tool_call_id with
            | Some id -> (
                match List.assoc_opt id calls with
                | Some call -> (
                    match Agent_loop.tool_call_summary call with
                    | Some summary -> with_replay_summary message summary
                    | None -> message)
                | None -> message)
            | None -> message))
    messages

(* State JSON uses zero for absent numeric usage fields; callers distinguish
   absence from a reported zero only through the raw usage records. *)
let optional_int_json value =
  `Int (match value with Some number -> number | None -> 0)

let optional_float_json = function
  | Some value when value >= 0. && value <= max_float -> `Float value
  | _ -> `Null

let breakdown_fields suffix (metrics : Usage_report.metrics) =
  let cost_total, cost_subtotal = Usage_report.cost_totals metrics in
  ["modelCalls" ^ suffix, `Int (Usage_report.model_calls metrics);
   "promptTokens" ^ suffix,
   optional_int_json (Usage_report.prompt_tokens metrics);
   "completionTokens" ^ suffix,
   optional_int_json (Usage_report.completion_tokens metrics);
   "totalTokens" ^ suffix, `Int (Usage_report.total_tokens metrics);
   "cachedPromptTokens" ^ suffix,
   optional_int_json (Usage_report.cached_prompt_tokens metrics);
   "cacheCreationTokens" ^ suffix,
   optional_int_json (Usage_report.cache_creation_tokens metrics);
   "cost" ^ suffix, optional_float_json cost_total;
   "costSubtotal" ^ suffix, optional_float_json cost_subtotal;
   "usageRecords" ^ suffix, `Int (Usage_report.usage_records metrics)]

let cost_metrics_fields metrics =
  breakdown_fields "" metrics
  @ ["cacheHitRate",
     (match Usage_report.cache_hit_rate metrics with
      | Some rate -> `Float rate
      | None -> `Null)]

let cost_metrics_json metrics = `Assoc (cost_metrics_fields metrics)

let cost_model_json total =
  let model =
    match Usage_report.model_metadata total with
    | Some metadata -> Model_profile.metadata_to_json metadata
    | None -> `Null
  in
  `Assoc (("model", model) :: cost_metrics_fields (Usage_report.model_metrics total))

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

let handle_get_state ~server command =
  let session_dir = server.session_dir in
  let id = server.id in
  let provider_model = server.provider_model in
  let profile = server.profile in
  let thinking = server.thinking in
  let current_metadata = server.current_metadata in
  let system_prompt_sources = server.system_prompt_sources in
  let prompt_active, pending_steer, pending_follow_up =
    state_snapshot server.state
  in
  let* aggregate = Usage_report.aggregate_session ~session_dir ~id in
  let session = Usage_report.session aggregate in
  let* session_name = Session.display_name session in
  let project_dir =
    match Project.of_env () with
    | Ok (Some attachment) -> Some attachment.Project.directory
    | Ok None | Error _ -> None
  in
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
  let own = Usage_report.own aggregate in
  let subagents = Usage_report.subagents aggregate in
  let inclusive = Usage_report.inclusive aggregate in
  let model_calls = Usage_report.model_calls inclusive in
  let usage_records = Usage_report.usage_records inclusive in
  let total_tokens = Usage_report.total_tokens inclusive in
  let cache_hit_rate =
    match Usage_report.cache_hit_rate own with
    | Some rate -> `Float rate
    | None -> `Null
  in
  let cost_total, cost_subtotal = Usage_report.cost_totals inclusive in
  let last_model = last_usage_metadata session.Session.entries in
  let* messages = Context.messages session in
  let* active = Session.active_path session in
  (* A malformed todo record is absent from state without hiding valid items. *)
  let* todo_items = Todo_core.current_items ~skip_invalid:true active in
  let todo_items =
    todo_items
    |> List.filter (fun (item : Todo_core.item) ->
         item.status <> Todo_core.Cancelled)
    |> List.sort (fun (a : Todo_core.item) (b : Todo_core.item) ->
         compare a.sequence b.sequence)
  in
  let todo_count =
    List.length
      (List.filter (fun (item : Todo_core.item) ->
         item.status = Todo_core.Pending
         || item.status = Todo_core.In_progress)
         todo_items)
  in
  let todo_items_json =
    `List
      (List.map
         (fun (item : Todo_core.item) ->
           `Assoc
             ["todoId", `String item.todo_id; "text", `String item.text;
              "status", `String (Todo_core.status_to_string item.status);
              "sequence", `Int item.sequence])
         todo_items)
  in
  let context_messages = List.length messages in
  let context_tokens =
    let messages =
      List.filter (fun message -> message.Context.role <> "system") messages
    in
    let messages =
      if server.system_prompt = "" then messages
      else
        { Context.role = "system"; content = `String server.system_prompt;
          tool_call_id = None; tool_name = None; tool_calls = [];
          details = None; thinking = None }
        :: messages
    in
    Agent_loop.estimate_tokens messages
  in
  let runtime =
    Runtime_visibility.status ~session_dir
      ?session_network:(Session.network session) ()
  in
  let data =
    `Assoc
      (["version", `String Version.version;
       "sessionId", `String id;
       "sessionName",
       (match session_name with Some name -> `String name | None -> `Null);
       "projectDir",
       (match project_dir with Some path -> `String path | None -> `Null);
       "gitBranch",
       (match project_dir with
        | Some path -> (
          match Git_branch.of_directory path with
          | Some branch -> `String branch
          | None -> `Null)
        | None -> `Null);
       "sessionFile", `String session_file;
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
       "isStreaming", `Bool prompt_active; "tokenStreaming", `Bool true;
       "activeSubagents", `Int (Subagent.active_count ());
       "todoCount", `Int todo_count;
       "todoItems", todo_items_json;
       "pendingQueue",
       `Assoc ["steer", `Int pending_steer; "followUp", `Int pending_follow_up];
       "modelCalls", `Int model_calls;
       "promptTokens",
       optional_int_json (Usage_report.prompt_tokens inclusive);
       "completionTokens",
       optional_int_json (Usage_report.completion_tokens inclusive);
       "totalTokens", `Int total_tokens;
       "cachedPromptTokens",
       optional_int_json (Usage_report.cached_prompt_tokens inclusive);
       "cacheCreationTokens",
       optional_int_json (Usage_report.cache_creation_tokens inclusive);
       "cacheHitRate", cache_hit_rate;
       "cost", optional_float_json cost_total;
       "costSubtotal", optional_float_json cost_subtotal;
       "contextMessages", `Int context_messages;
       "contextTokens", `Int context_tokens;
       "contextWindow",
       (match server.context_window with
        | Some window -> `Int window
        | None -> `Null);
       "sessionEntries", `Int (List.length session.Session.entries);
       "usageRecords", `Int usage_records]
      @ breakdown_fields "Own" own
      @ breakdown_fields "Subagents" subagents
      @ ["subagentUsageUnknown",
         `Bool (Usage_report.subagent_usage_unknown aggregate)]
      @ Runtime_visibility.fields runtime)
  in
  command_response (Util.string_field "id" command) "get_state" true (`Data data)

let handle_get_cost ~server command =
  let* aggregate =
    Usage_report.aggregate_session ~session_dir:server.session_dir ~id:server.id
  in
  let models =
    `List (List.map cost_model_json (Usage_report.model_breakdown aggregate))
  in
  let data =
    `Assoc
      ["own", cost_metrics_json (Usage_report.own aggregate);
       "inclusive", cost_metrics_json (Usage_report.inclusive aggregate);
       "models", models;
       "subagentUsageUnknown",
       `Bool (Usage_report.subagent_usage_unknown aggregate)]
  in
  command_response (Util.string_field "id" command) "get_cost" true (`Data data)

let handle_get_subagents ~server command =
  let* children =
    Subagent.active_status ~session_dir:server.session_dir ~parent_id:server.id ()
  in
  let data = `Assoc ["children", `List children] in
  command_response (Util.string_field "id" command) "get_subagents" true (`Data data)

let hidden_unicode_fields report =
  let summary = Hidden_unicode.summary report in
  if summary = "" then [] else [ "hiddenUnicode", `String summary ]

let handle_get_messages ~server command =
  let* session = Store.read ~session_dir:server.session_dir ~id:server.id in
  let* messages, hidden_report = Context.messages_with_report session in
  let messages = replay_messages messages in
  let fields =
    ["messages", `List (List.map message_json messages)]
    @ hidden_unicode_fields hidden_report
  in
  let data = `Assoc fields in
  command_response (Util.string_field "id" command) "get_messages" true (`Data data)

let migrate_first_error =
  "version 1 sessions must be migrated with import-pi before mutation"

let ensure_mutable session =
  if Session.header_version session = 1 then Error migrate_first_error else Ok ()

let parse_images ~label request =
  match Util.field "images" request with
  | None -> Ok []
  | Some (`List values) ->
    let rec loop acc = function
      | [] -> Ok (List.rev acc)
      | value :: rest -> (
        match Image.of_json value with
        | Error error -> Error error
        | Ok image ->
          let acc = image :: acc in
          if List.length acc > Image.max_images_per_message then
            Error
              (Printf.sprintf "a message exceeds %d images"
                 Image.max_images_per_message)
          else loop acc rest)
    in
    loop [] values
  | Some _ -> Error (label ^ " images must be an array")

let parse_prompt_request ~label request =
  let* message =
    match Util.string_field "message" request with
    | Some message -> Ok message
    | None -> Error (label ^ " command requires a message string")
  in
  let message, hidden_report = Hidden_unicode.clean ~coordinate:"message" message in
  let* images = parse_images ~label request in
  Ok
    (message, images, Image.make_user_content ~text:message images, hidden_report)

let parse_streaming_behavior request =
  match Util.field "streamingBehavior" request with
  | None -> Ok None
  | Some (`String "steer") -> Ok (Some Steering)
  | Some (`String "followUp") -> Ok (Some Follow_up)
  | Some _ -> Error "streamingBehavior must be \"steer\" or \"followUp\""

let validate_prompt_images ~server ~session ~pending content images =
  if images = [] then Ok ()
  else
    let* loaded =
      Model.load_selected ?profile:server.profile ?thinking:server.thinking
        ~path:server.models_path ~provider_model:server.provider_model ()
    in
    let* previous = Context.messages session in
    let contents =
      List.map
        (fun message -> message.Context.role, message.Context.content)
        previous
      @ List.map (fun content -> "user", content) pending
      @ ["user", content]
    in
    Image.validate_request
      ~supports_images:loaded.Model.capability.Model.config.Model.supports_images
      contents

(* technical-debt: state mutex spans I/O; snapshot/re-check with settlement
   tests if RPC latency matters. The lock currently covers session/model I/O,
   response writes, and queue append callbacks to keep validation and
   settlement atomic. *)
let enqueue_parsed ~server ~kind ~response_command ~request ~message ~images ~content
    ~hidden_report =
  with_state server.state (fun () ->
      if not server.state.prompt_active then Error "no active prompt"
      else if not (Steering.accepting server.state.queues) then
        Error "prompt is ending; steering queue is closed"
      else if Cancel.cancel_requested () then Error Cancel.cancellation_message
      else
        let* session = Store.read ~session_dir:server.session_dir ~id:server.id in
        let* () = ensure_mutable session in
        let pending = Steering.pending_contents server.state.queues in
        let* () =
          validate_prompt_images ~server ~session ~pending content images
        in
        let* () =
          if Cancel.cancel_requested () then Error Cancel.cancellation_message
          else Ok ()
        in
        let queued = { message; content } in
        Steering.enqueue server.state.queues kind queued (fun () ->
            command_response (Util.string_field "id" request) response_command true
              (`Data
                 (`Assoc
                    (["disposition", `String "queued"]
                     @ hidden_unicode_fields hidden_report)))))

let handle_enqueue_command ~server ~kind ~label request =
  let response_command =
    match kind with Steering -> "steer" | Follow_up -> "follow_up"
  in
  let active, _, _ = state_snapshot server.state in
  if not active then
    command_response (Util.string_field "id" request) response_command false
      (`Error "no active prompt")
  else
    let* message, images, content, hidden_report =
      parse_prompt_request ~label request
    in
    enqueue_parsed ~server ~kind ~response_command ~request ~message ~images ~content
      ~hidden_report

let handle_clear_queue ~server command =
  let steering, follow_up =
    with_state server.state (fun () -> Steering.clear server.state.queues)
  in
  command_response (Util.string_field "id" command) "clear_queue" true
    (`Data
       (`Assoc
          ["steering", `List (List.map (fun text -> `String text) steering);
           "followUp", `List (List.map (fun text -> `String text) follow_up)]))

(* The state lock also covers each durable append in Steering.drain. Moving
   that callback outside the lock would require a settlement/cancellation
   re-check and is intentionally left for a separately tested refactor. *)
let drain_queues ~server ~include_follow_up ~final_turn ~append () =
  with_state server.state (fun () ->
      if not server.state.prompt_active then Error "no active prompt"
      else if Cancel.cancel_requested () then Error Cancel.cancellation_message
      else
        Steering.drain server.state.queues ~include_follow_up ~final_turn
          ~append:(fun content ->
              if Cancel.cancel_requested () then Error Cancel.cancellation_message
              else append content)
          ())

let join_worker state =
  let worker =
    with_state state (fun () ->
        let worker = state.worker in
        state.worker <- None;
        worker)
  in
  match worker with Some thread -> Thread.join thread | None -> ()

let run_prompt_worker ~server ~command ~prompt_content ~hidden_report =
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
      with_state server.state (fun () ->
          Steering.set_accepting server.state.queues false;
          server.state.prompt_active <- false;
          ignore (Steering.clear server.state.queues);
          Atomic.set server.state.active_signal false);
      if !started && not !settled then (
        if Cancel.cancel_requested () then
          ignore (settle true (Some Cancel.cancellation_message))
        else ignore (settle true (Some "prompt ended without settlement")));
      Cancel.reset_cancel ())
    (fun () ->
      (* Activation owns one settlement attempt even if a start write fails. *)
      started := true;
      let* () =
        response (Util.string_field "id" command) "prompt" true
          (`Data
             (`Assoc
                (["disposition", `String "started"]
                 @ hidden_unicode_fields hidden_report)))
      in
      let* () =
        event
          (`Assoc
            ["type", `String "message_start";
             "message",
             `Assoc ["role", `String "user";
                     "content", Content.display_content prompt_content]])
      in
      try
        let result =
          Runner.run_tools_with_thinking_and_compaction_callbacks_and_system_prompt_content_and_queue_drain
            ~drain_queues:(drain_queues ~server)
            ~system_prompt:server.system_prompt
            ~profile:server.profile ~thinking:server.thinking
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
            ~on_tool_call:(fun (call_id, tool_name, summary, started_at) ->
              ignore
                (event (tool_call_start_event ?started_at call_id tool_name summary)))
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
            ~session_dir:server.session_dir ~id:server.id
            ~provider_model:server.provider_model ~models_path:server.models_path
            ~prompt_content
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

let start_prompt ~server ~command ~prompt_content ~hidden_report =
  try
    join_worker server.state;
    Cancel.reset_cancel ();
    set_prompt_active server.state true;
    with_state server.state (fun () ->
        ignore (Steering.clear server.state.queues));
    let thread =
      Thread.create
        (fun () ->
          ignore (run_prompt_worker ~server ~command ~prompt_content ~hidden_report))
        ()
    in
    with_state server.state (fun () -> server.state.worker <- Some thread);
    Ok ()
  with exn ->
    set_prompt_active server.state false;
    Cancel.reset_cancel ();
    command_response (Util.string_field "id" command) "prompt" false
      (`Error (Hidden_unicode.hidden_error hidden_report (Printexc.to_string exn)))

let handle_prompt_request ~server command =
  let* behavior = parse_streaming_behavior command in
  let active, _, _ = state_snapshot server.state in
  if active then
    match behavior with
    | None ->
      command_response (Util.string_field "id" command) "prompt" false
        (`Error "prompt command requires streamingBehavior while a prompt is active")
    | Some kind ->
      let* message, images, content, hidden_report =
        parse_prompt_request ~label:"prompt" command
      in
      enqueue_parsed ~server ~kind ~response_command:"prompt" ~request:command
        ~message ~images ~content ~hidden_report
  else
    let* _, images, prompt_content, hidden_report =
      parse_prompt_request ~label:"prompt" command
    in
    let* session = Store.read ~session_dir:server.session_dir ~id:server.id in
    let* () = ensure_mutable session in
    let* () = validate_prompt_images ~server ~session ~pending:[] prompt_content images in
    let* () =
      Store.with_run_lock ~session_dir:server.session_dir ~id:server.id (fun () -> Ok ())
    in
    start_prompt ~server ~command ~prompt_content ~hidden_report

let handle_rollback ~server command =
  let session_dir = server.session_dir in
  let id = server.id in
  let* session = Store.read ~session_dir ~id in
  let* () = ensure_mutable session in
  let* target_id =
    match Util.string_field "targetId" command with
    | Some target_id when target_id <> "" -> Ok target_id
    | _ -> Error "rollback command requires a non-empty targetId string"
  in
  let* entry_id = Store.rollback ~session_dir ~id ~target_id in
  command_response (Util.string_field "id" command) "rollback" true
    (`Data (`Assoc ["entryId", `String entry_id]))

let handle_context_edit ~server command =
  let session_dir = server.session_dir in
  let id = server.id in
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
  command_response (Util.string_field "id" command) "context_edit" true
    (`Data (`Assoc ["entryId", `String entry_id]))

let handle_set_name ~server command =
  let session_dir = server.session_dir in
  let id = server.id in
  let* name =
    match Util.string_field "name" command with
    | Some name -> Ok name
    | None -> Error "set_name command requires a string name"
  in
  let* entry_id = Store.set_session_name ~session_dir ~id ~name in
  let* session = Store.read ~session_dir ~id in
  let* session_name = Session.display_name session in
  command_response (Util.string_field "id" command) "set_name" true
    (`Data
       (`Assoc
          ["entryId", `String entry_id;
           "sessionName",
           (match session_name with Some name -> `String name | None -> `Null)]))

let handle_compact ~server command =
  let session_dir = server.session_dir in
  let id = server.id in
  let* session = Store.read ~session_dir ~id in
  let* () = ensure_mutable session in
  let* keep_user_turns =
    match Util.field "keepUserTurns" command with
    | None -> Ok 1
    | Some (`Int value) when value >= 0 -> Ok value
    | Some _ -> Error "compact command requires a non-negative integer keepUserTurns"
  in
  let* entry_id = Store.compact_auto ~session_dir ~id ~keep_user_turns in
  command_response (Util.string_field "id" command) "compact" true
    (`Data (`Assoc ["entryId", `String entry_id]))

let handle_command ~server command =
  match Util.string_field "type" command with
  | Some "get_state" -> handle_get_state ~server command
  | Some "get_cost" -> handle_get_cost ~server command
  | Some "get_subagents" -> handle_get_subagents ~server command
  | Some "get_messages" -> handle_get_messages ~server command
  | Some "prompt" -> handle_prompt_request ~server command
  | Some "steer" -> handle_enqueue_command ~server ~kind:Steering ~label:"steer" command
  | Some "follow_up" ->
    handle_enqueue_command ~server ~kind:Follow_up ~label:"follow_up" command
  | Some "clear_queue" -> handle_clear_queue ~server command
  | Some (("rollback" | "context_edit" | "compact" | "set_name") as name) ->
    let active, _, _ = state_snapshot server.state in
    if active then
      command_response (Util.string_field "id" command) name false
        (`Error ("cannot " ^ name ^ " while a prompt is active"))
    else
      (match name with
       | "rollback" -> handle_rollback ~server command
       | "context_edit" -> handle_context_edit ~server command
       | "compact" -> handle_compact ~server command
       | "set_name" -> handle_set_name ~server command
       | _ -> assert false)
  | _ -> command_response (Util.string_field "id" command) "unknown" false (`Error "unknown command")

let handle_command_safely ~server command =
  try
    match handle_command ~server command with
    | Ok () -> Ok ()
    | Error error ->
      let command_name =
        match Util.string_field "type" command with
        | Some name -> name
        | None -> "unknown"
      in
      response (Util.string_field "id" command) command_name false (`Error error)
  with
  | Response_write_failed _ -> Ok ()
  | exn ->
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

type nonblocking_read = [ `Line of string | `Eof | `Would_block ]
type error_read = [ `Data of string | `Eof | `Would_block ]

type connection = {
  server_out : in_channel;
  server_in : out_channel;
  server_err : in_channel;
  pid : int;
  mutable closed : bool;
  mutable input_closed : bool;
  mutable read_pending : string;
  mutable read_eof : bool;
  read_chunk : Bytes.t;
}

let open_connection_with_options ~session_dir ~id ~provider_model ~models_path ~profile
    ~thinking =
  try
    let executable =
      match Sys.getenv_opt "BOILERPLATE_BIN" with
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
      { server_out; server_in; server_err; pid; closed = false; input_closed = false;
        read_pending = ""; read_eof = false; read_chunk = Bytes.create 4096 }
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

let output_fd connection = Unix.descr_of_in_channel connection.server_out
let error_fd connection = Unix.descr_of_in_channel connection.server_err

let read_nonblocking fd bytes =
  let ready, _, _ = Unix.select [ fd ] [] [] 0. in
  if ready = [] then None
  else Some (Unix.read fd bytes 0 (Bytes.length bytes))

let take_buffered_line connection =
  let pending = connection.read_pending in
  let rec newline index =
    if index >= String.length pending then None
    else if pending.[index] = '\n' then Some index
    else newline (index + 1)
  in
  match newline 0 with
  | Some index ->
    let line = String.sub pending 0 index in
    connection.read_pending <-
      String.sub pending (index + 1) (String.length pending - index - 1);
    `Line line
  | None when connection.read_eof && pending = "" -> `Eof
  | None when connection.read_eof ->
    connection.read_pending <- "";
    `Line pending
  | None -> `Would_block

let read_line_nonblocking connection =
  if connection.closed then Error "RPC connection is closed"
  else
    match take_buffered_line connection with
    | `Line _ | `Eof as result -> Ok result
    | `Would_block -> (
      if connection.read_eof then Ok `Eof
      else
        try
          match read_nonblocking (output_fd connection) connection.read_chunk with
          | None -> Ok `Would_block
          | Some count ->
            if count = 0 then (
              connection.read_eof <- true;
              Ok (take_buffered_line connection))
            else (
              connection.read_pending <-
                connection.read_pending
                ^ Bytes.sub_string connection.read_chunk 0 count;
              Ok (take_buffered_line connection))
        with
        | Unix.Unix_error (Unix.EAGAIN, _, _) | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
          Ok `Would_block
        | Unix.Unix_error (Unix.EINTR, _, _) -> Ok `Would_block
        | exn -> Error (Printexc.to_string exn))

let read_error_nonblocking connection =
  if connection.closed then Error "RPC connection is closed"
  else
    try
      match read_nonblocking (error_fd connection) connection.read_chunk with
      | None -> Ok `Would_block
      | Some count ->
        if count = 0 then Ok `Eof
        else Ok (`Data (Bytes.sub_string connection.read_chunk 0 count))
    with
    | Unix.Unix_error (Unix.EAGAIN, _, _) | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
      Ok `Would_block
    | Unix.Unix_error (Unix.EINTR, _, _) -> Ok `Would_block
    | exn -> Error (Printexc.to_string exn)

let interrupt_connection connection =
  if connection.closed then Error "RPC connection is closed"
  else
    try Unix.kill connection.pid Sys.sigint; Ok ()
    with exn -> Error (Printexc.to_string exn)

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
    match Sys.getenv_opt "BOILERPLATE_PROFILE" with
    | Some name when name <> "" -> true
    | _ -> false
  in
  let* current_metadata, context_window =
    if provider_model = "" || profile <> None || thinking <> None || configured_default then
      let* loaded =
        Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
      in
      Ok
        ( Some loaded.Model.effective.metadata,
          loaded.Model.capability.Model.config.Model.context_window )
    else
      let context_window =
        if provider_model = "" then Ok None
        else
          match Model.registry_context_window ~path:models_path ~provider_model with
          | Ok window -> Ok window
          | Error _ -> Ok None
      in
      let* context_window = context_window in
      Ok (legacy_metadata provider_model None None, context_window)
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
  (* A new RPC connection is a fresh resume boundary, even when the process
     inherited tracker state from its parent. *)
  Read_tracker.reset_all ();
  let state =
    { mutex = Mutex.create (); prompt_active = false;
      queues = Steering.create ~accepting:false; worker = None;
      active_signal = Atomic.make false }
  in
  let server =
    { system_prompt; system_prompt_sources; session_dir; id; provider_model;
      models_path; profile; thinking; current_metadata; context_window; state }
  in
  Subagent.set_active_count_listener (fun count ->
    ignore (event (subagent_count_event count)));
  Model.set_attempt_error_listener (fun message ->
    ignore (event (request_error_event message)));
  let previous_sigint =
    Sys.signal Sys.sigint
      (Sys.Signal_handle (fun _ ->
         if Atomic.get state.active_signal then Cancel.request_cancel ()))
  in
  let rec clear_stdin_nonblocking () =
    try Unix.clear_nonblock Unix.stdin
    with Unix.Unix_error (Unix.EINTR, _, _) -> clear_stdin_nonblocking ()
  in
  let rec read_input () =
    try
      clear_stdin_nonblocking ();
      input_line stdin
    with
    | Unix.Unix_error (Unix.EINTR, _, _) -> read_input ()
    | Sys_blocked_io ->
      clear_stdin_nonblocking ();
      read_input ()
  in
  let rec loop () =
    try
      let line = read_input () in
      match Yojson.Basic.from_string line with
      | exception Yojson.Json_error message ->
        ignore (response None "parse" false (`Error message));
        loop ()
      | command ->
        ignore (handle_command_safely ~server command);
        loop ()
    with
    | End_of_file -> Ok ()
    | exn -> Error (Printexc.to_string exn)
  in
  Fun.protect
    ~finally:(fun () ->
      (try join_worker state with _ -> ());
      Cancel.reset_cancel ();
      Sys.set_signal Sys.sigint previous_sigint)
    (fun () -> loop ())

let serve_with_options_and_system_prompt ~system_prompt ~session_dir ~id ~provider_model
    ~models_path ~profile ~thinking =
  serve_with_options_and_system_prompt_and_sources ~system_prompt
    ~system_prompt_sources:[Prompt_runtime.source "injected" None]
    ~session_dir ~id ~provider_model ~models_path ~profile ~thinking

let serve_with_options ~session_dir ~id ~provider_model ~models_path ~profile ~thinking =
  let* loaded = Prompt_runtime.load_detailed ~session_dir () in
  serve_with_options_and_system_prompt_and_sources ~system_prompt:loaded.prompt
    ~system_prompt_sources:loaded.sources ~session_dir ~id ~provider_model
    ~models_path ~profile ~thinking

let serve_with_system_prompt ~system_prompt ~session_dir ~id ~provider_model ~models_path =
  serve_with_options_and_system_prompt ~system_prompt ~session_dir ~id ~provider_model
    ~models_path ~profile:None ~thinking:None

let serve ~session_dir ~id ~provider_model ~models_path =
  serve_with_options ~session_dir ~id ~provider_model ~models_path ~profile:None
    ~thinking:None
