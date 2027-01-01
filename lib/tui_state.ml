type entry_kind =
  | User
  | Assistant
  | Tool_result
  | Thinking
  | Error
  | Notice
  | Session_notice

type entry = {
  kind : entry_kind;
  mutable text : string;
  mutable streaming : bool;
  mutable has_delta : bool;
  started_at : float option;
}

type t = {
  mutable entries_rev : entry list;
  mutable active_tool_calls : (string * entry) list;
  mutable session_id : string;
  mutable session_name : string option;
  mutable project_dir : string option;
  mutable git_branch : string option;
  mutable active : bool;
  mutable streaming : bool;
  mutable active_subagents : int;
  mutable todo_count : int;
  mutable show_thinking : bool;
  mutable wrap : bool;
  mutable model : string;
  mutable profile : string option;
  mutable thinking : string;
  mutable total_tokens : int option;
  mutable prompt_tokens : int option;
  mutable completion_tokens : int option;
  mutable context_messages : int option;
  mutable context_tokens : int option;
  mutable context_window : int option;
  mutable cache_hit_rate : float option;
  mutable cost : float option;
  mutable pending_steer : int;
  mutable pending_follow_up : int;
  mutable pending_steer_unacked : int;
  mutable pending_follow_up_unacked : int;
  mutable pending_steer_accepted : int;
  mutable pending_follow_up_accepted : int;
  mutable pending_clear : int;
  mutable pending_total : int option;
  mutable queued_text : string option;
  mutable revision : int;
}

type command =
  | State
  | Cost
  | Subagents
  | Todo
  | Messages
  | Compact of int option
  | Thinking of bool
  | Wrap of bool option
  | Theme of Terminal_style.theme option
  | Image_list
  | Image_clear
  | Image_add of string list
  | Scratchpad
  | New
  | Resume
  | Fork of string option * string option
  | Rollback of string option
  | Name of string option
  | Help
  | Quit
  | Invalid of string

let create ~session_id ~show_thinking =
  { entries_rev = []; active_tool_calls = []; session_id; session_name = None;
    project_dir = None;
    git_branch = None;
    active = false; streaming = false; active_subagents = 0; todo_count = 0;
    show_thinking; wrap = true; model = "unknown"; profile = None; thinking = "off";
    total_tokens = None; prompt_tokens = None; completion_tokens = None;
    context_messages = None; context_tokens = None; context_window = None;
    cache_hit_rate = None; cost = None;
    pending_steer = 0; pending_follow_up = 0;
    pending_steer_unacked = 0; pending_follow_up_unacked = 0;
    pending_steer_accepted = 0; pending_follow_up_accepted = 0;
    pending_clear = 0; pending_total = None; queued_text = None; revision = 0 }

let entries state = List.rev state.entries_rev

let user_messages state =
  entries state
  |> List.filter_map (fun entry ->
       if entry.kind = User then Some entry.text else None)

let visible_entries state =
  List.filter
    (fun entry -> entry.kind <> Thinking || state.show_thinking)
    (entries state)

let touch state = state.revision <- state.revision + 1

let add_entry state kind text =
  state.entries_rev <-
    { kind; text; streaming = false; has_delta = false; started_at = None }
    :: state.entries_rev;
  touch state

let add_notice state text = add_entry state Notice text
let add_session_notice state text = add_entry state Session_notice text
let add_error state text = add_entry state Error text

let reset_for_session state ~session_id =
  state.entries_rev <- [];
  state.active_tool_calls <- [];
  state.session_id <- session_id;
  state.session_name <- None;
  state.project_dir <- None;
  state.git_branch <- None;
  state.active <- false;
  state.streaming <- false;
  state.active_subagents <- 0;
  state.todo_count <- 0;
  state.model <- "unknown";
  state.profile <- None;
  state.thinking <- "off";
  state.total_tokens <- None;
  state.prompt_tokens <- None;
  state.completion_tokens <- None;
  state.context_messages <- None;
  state.context_tokens <- None;
  state.context_window <- None;
  state.cache_hit_rate <- None;
  state.cost <- None;
  state.pending_steer <- 0;
  state.pending_follow_up <- 0;
  state.pending_steer_unacked <- 0;
  state.pending_follow_up_unacked <- 0;
  state.pending_steer_accepted <- 0;
  state.pending_follow_up_accepted <- 0;
  state.pending_clear <- 0;
  state.pending_total <- None;
  state.queued_text <- None;
  touch state

let toggle_thinking state =
  state.show_thinking <- not state.show_thinking;
  touch state

let note_steer_submission state =
  state.pending_steer <- state.pending_steer + 1;
  state.pending_steer_unacked <- state.pending_steer_unacked + 1

let note_follow_up_submission state =
  state.pending_follow_up <- state.pending_follow_up + 1;
  state.pending_follow_up_unacked <- state.pending_follow_up_unacked + 1

let field name json =
  match json with `Assoc fields -> List.assoc_opt name fields | _ -> None

let string_field name json =
  match field name json with Some (`String value) -> Some value | _ -> None

let int_field name json =
  match field name json with Some (`Int value) -> Some value | _ -> None

let float_field name json =
  match field name json with Some (`Float value) -> Some value | _ -> None

let number_field name json =
  match field name json with
  | Some (`Float value) when value >= 0. && value <= max_float -> Some value
  | Some (`Int value) when value >= 0 -> Some (float_of_int value)
  | _ -> None

let bool_field name json =
  match field name json with Some (`Bool value) -> Some value | _ -> None

let content_texts content =
  match content with
  | `String text -> [ text ]
  | `List blocks ->
    List.filter_map
      (fun block ->
        match block with
        | `Assoc fields -> (
          match List.assoc_opt "type" fields, List.assoc_opt "text" fields with
          | Some (`String "text"), Some (`String text) -> Some text
          | _ -> None)
        | _ -> None)
      blocks
  | _ -> []

let message_parts record =
  match field "message" record with
  | Some message ->
    string_field "role" message,
    (match field "content" message with Some content -> content_texts content | None -> []),
    string_field "reasoning_content" message
  | None -> None, [], None

let append_entry_text entry text =
  if text <> "" then (
    entry.text <- entry.text ^ text;
    entry.has_delta <- true)

let add_or_append state kind text =
  match state.entries_rev with
  | entry :: _ when entry.kind = kind && entry.streaming ->
    append_entry_text entry text;
    touch state
  | _ ->
    let entry =
      { kind; text; streaming = true; has_delta = text <> ""; started_at = None }
    in
    state.entries_rev <- entry :: state.entries_rev;
    touch state

let finish_thinking_entries state =
  List.iter
    (fun entry -> if entry.kind = Thinking then entry.streaming <- false)
    state.entries_rev

let finish_message_entries state =
  List.iter
    (fun entry ->
      if entry.kind = Assistant || entry.kind = Thinking then
        entry.streaming <- false)
    state.entries_rev

let handle_message_start state record =
  let role, texts, _ = message_parts record in
  (match role with
   | Some "user" ->
     finish_thinking_entries state;
     add_entry state User (String.concat "" texts)
   | Some "assistant" ->
     state.active <- true;
     state.streaming <- true;
     finish_thinking_entries state;
     add_or_append state Assistant (String.concat "" texts)
   | _ -> ());
  touch state

let handle_message_update state record =
  let _, texts, _ = message_parts record in
  let text = String.concat "" texts in
  if text <> "" then (
    state.active <- true;
    state.streaming <- true;
    finish_thinking_entries state;
    add_or_append state Assistant text;
    touch state)

let handle_message_end state record =
  let _, texts, _ = message_parts record in
  let text = String.concat "" texts in
  finish_message_entries state;
  (match state.entries_rev with
   | entry :: _ when entry.kind = Assistant && entry.has_delta ->
     entry.streaming <- false
   | entry :: _ when entry.kind = Assistant ->
     if text <> "" then append_entry_text entry text;
     entry.streaming <- false
   | _ ->
     if text <> "" then
       state.entries_rev <-
         { kind = Assistant; text; streaming = false; has_delta = false;
           started_at = None }
         :: state.entries_rev);
  state.streaming <- false;
  touch state

let handle_request_error state record =
  finish_message_entries state;
  add_error state
    (Option.value (string_field "error" record)
       ~default:"model request failed; retrying");
  touch state

let handle_thinking state record =
  match string_field "text" record with
  | Some text when text <> "" -> add_or_append state Thinking text
  | _ -> ()

let handle_tool_call_start state record =
  finish_message_entries state;
  match string_field "toolCallId" record with
  | None -> ()
  | Some call_id ->
    let summary =
      match string_field "summary" record with
      | Some summary when summary <> "" -> summary
      | _ -> (
        match string_field "toolName" record with
        | Some name -> name
        | None -> "tool")
    in
    List.iter
      (fun (id, existing : string * entry) ->
        if id = call_id then existing.streaming <- false)
      state.active_tool_calls;
    let entry =
      { kind = Tool_result; text = summary; streaming = true; has_delta = false;
        started_at = number_field "startedAt" record }
    in
    state.entries_rev <- entry :: state.entries_rev;
    state.active_tool_calls <-
      (call_id, entry)
      :: List.filter (fun (id, _) -> id <> call_id) state.active_tool_calls;
    touch state

let handle_subagent_count state record =
  match int_field "active" record with
  | Some count when count >= 0 ->
    state.active_subagents <- count;
    touch state
  | _ -> ()

let handle_tool_result state record =
  let summary =
    match string_field "summary" record with
    | Some summary when summary <> "" -> summary
    | _ -> (
      match string_field "toolName" record with
      | Some name -> name
      | None -> "unknown tool")
  in
  finish_message_entries state;
  let call_id = string_field "toolCallId" record in
  let matched =
    match call_id with
    | None -> None
    | Some id -> List.find_opt (fun (existing, _) -> existing = id) state.active_tool_calls
  in
  (match matched with
   | Some (_, entry) ->
     entry.text <- summary;
     entry.streaming <- false;
     state.active_tool_calls <-
       List.filter (fun (existing, _) -> Some existing <> call_id)
         state.active_tool_calls;
     touch state
   | None -> add_entry state Tool_result summary);
  state.streaming <- false

let handle_compaction state record =
  let entry_id = Option.value (string_field "entryId" record) ~default:"unknown" in
  let number name = Option.value (int_field name record) ~default:0 in
  add_notice state
    (Printf.sprintf "context_compacted: %s keepUserTurns=%d messages=%d->%d"
       entry_id (number "keepUserTurns") (number "beforeMessages")
       (number "afterMessages"))

let model_text model =
  let provider = Option.value (string_field "provider" model) ~default:"unknown" in
  let model_id = Option.value (string_field "modelId" model) ~default:"unknown" in
  provider ^ "/" ^ model_id

let set_pending name target state =
  match int_field name state with
  | Some value when value >= 0 -> target value
  | _ -> ()

let apply_pending_queue state data =
  (* Flat aliases are compatibility fallbacks. Nested pendingQueue fields win
     when both shapes are present; an explicit nested total is authoritative. *)
  set_pending "pendingSteer" (fun value -> state.pending_steer <- value) data;
  set_pending "pendingFollowUp" (fun value -> state.pending_follow_up <- value) data;
  set_pending "pendingClearQueue" (fun value -> state.pending_clear <- value) data;
  match field "pendingQueue" data with
  | Some (`Int total) when total >= 0 -> state.pending_total <- Some total
  | Some (`Assoc fields) ->
    state.pending_total <-
      (match List.assoc_opt "total" fields with
       | Some (`Int total) when total >= 0 -> Some total
       | _ -> None);
    (match List.assoc_opt "steer" fields with
     | Some (`Int value) when value >= 0 ->
       state.pending_steer_accepted <- 0;
       state.pending_steer <- value + state.pending_steer_unacked
     | _ -> ());
    (match List.assoc_opt "followUp" fields with
     | Some (`Int value) when value >= 0 ->
       state.pending_follow_up_accepted <- 0;
       state.pending_follow_up <- value + state.pending_follow_up_unacked
     | _ -> ());
    (match List.assoc_opt "clearQueue" fields with
     | Some (`Int value) when value >= 0 -> state.pending_clear <- value
     | _ -> ())
  | _ -> ()

let apply_session_name state data =
  match field "sessionName" data with
  | Some (`String name) when name <> "" -> state.session_name <- Some name
  | Some (`String _) | Some `Null -> state.session_name <- None
  | _ -> ()

let apply_state state data =
  (match string_field "sessionId" data with Some id -> state.session_id <- id | None -> ());
  apply_session_name state data;
  (match field "projectDir" data with
   | Some (`String path) when path <> "" -> state.project_dir <- Some path
   | Some (`String _) | Some `Null -> state.project_dir <- None
   | _ -> ());
  state.git_branch <- string_field "gitBranch" data;
  (match field "model" data with
   | Some model ->
     state.model <- model_text model;
     state.profile <- string_field "profile" model;
     state.thinking <- Option.value (string_field "thinking" model) ~default:"off"
   | None -> ());
  (match field "profile" data with
   | Some (`String profile) -> state.profile <- Some profile
   | Some `Null -> state.profile <- None
   | _ -> ());
  (match string_field "thinking" data with Some thinking -> state.thinking <- thinking | None -> ());
  (match bool_field "isStreaming" data with
   | Some active ->
     state.active <- active;
     if not active then state.streaming <- false
   | None -> ());
  (match bool_field "tokenStreaming" data with Some streaming -> state.streaming <- streaming | None -> ());
  set_pending "activeSubagents"
    (fun value -> state.active_subagents <- value) data;
  set_pending "todoCount" (fun value -> state.todo_count <- value) data;
  (match int_field "totalTokens" data with Some value -> state.total_tokens <- Some value | None -> ());
  (match int_field "promptTokens" data with Some value -> state.prompt_tokens <- Some value | None -> ());
  (match int_field "completionTokens" data with
   | Some value -> state.completion_tokens <- Some value
   | None -> ());
  (match int_field "contextMessages" data with
   | Some value -> state.context_messages <- Some value
   | None -> ());
  (match int_field "contextTokens" data with
   | Some value when value >= 0 -> state.context_tokens <- Some value
   | _ -> ());
  (match field "contextWindow" data with
   | Some (`Int value) when value > 0 -> state.context_window <- Some value
   | Some `Null -> state.context_window <- None
   | _ -> ());
  state.cache_hit_rate <- float_field "cacheHitRate" data;
  state.cost <- number_field "cost" data;
  apply_pending_queue state data;
  touch state

let queued_text_from_json json =
  let rec from_value = function
    | `String text -> Some text
    | `List values ->
      let texts = List.filter_map from_value values in
      if texts = [] then None else Some (String.concat "\n" texts)
    | `Assoc fields -> (
      match List.assoc_opt "steering" fields, List.assoc_opt "followUp" fields with
      | Some steering, Some follow_up ->
        let texts =
          [from_value steering; from_value follow_up]
          |> List.filter_map (fun text -> text)
          |> List.filter (fun text -> text <> "")
        in
        if texts = [] then None else Some (String.concat "\n" texts)
      | Some steering, None -> from_value steering
      | None, Some follow_up -> from_value follow_up
      | None, None -> (
        match
          List.find_map
            (fun name ->
              match List.assoc_opt name fields with
              | Some (`String text) -> Some text
              | Some (`List _ as value) -> from_value value
              | _ -> None)
            ["queuedText"; "queued"; "message"; "text"; "messages"]
        with
        | Some text -> Some text
        | None -> None))
    | _ -> None
  in
  from_value json

let replay_preview text =
  let lines = String.split_on_char '\n' text in
  let rec first = function
    | [] -> ""
    | line :: rest ->
        let trimmed = String.trim line in
        if trimmed = "" then first rest else trimmed
  in
  let line = first lines in
  if String.length line <= 120 then line
  else
    let rec cut index =
      if index <= 0 then 0
      else if Char.code line.[index] land 0xC0 = 0x80 then cut (index - 1)
      else index
    in
    String.sub line 0 (cut 120) ^ "..."

let replay_summary_preview text =
  let normalized =
    String.map
      (fun character ->
        match character with
        | '\n' | '\r' | '\t' -> ' '
        | character -> character)
      text
    |> String.split_on_char ' '
    |> List.filter (fun word -> word <> "")
    |> String.concat " "
  in
  replay_preview normalized

let add_messages state data =
  match field "messages" data with
  | Some (`List messages) ->
    if not state.active then
      state.entries_rev <-
        List.filter (fun entry -> entry.kind = Session_notice) state.entries_rev;
    List.iter
      (fun message ->
        let role = string_field "role" message in
        let texts =
          match field "content" message with Some content -> content_texts content | None -> []
        in
        let text = String.concat "" texts in
        (match role with
         | Some "user" -> add_entry state User text
         | Some "assistant" -> add_entry state Assistant text
         | Some "toolResult" ->
           let summary =
             let valid = function
               | Some (`String summary) when String.trim summary <> "" ->
                   Some summary
               | _ -> None
             in
             match field "details" message with
             | Some (`Assoc fields) -> (
                 match valid (List.assoc_opt "replaySummary" fields) with
                 | Some _ as summary -> summary
                 | None -> valid (List.assoc_opt "summary" fields))
             | _ -> None
           in
           let name =
             Option.value (string_field "toolName" message) ~default:"tool"
           in
           (match summary with
           | Some summary ->
               let preview = replay_summary_preview summary in
               add_entry state Tool_result
                 (if preview = "" then name else preview)
           | None ->
               let preview = replay_preview text in
               let label =
                 if preview = "" then name else name ^ ": " ^ preview
               in
               add_entry state Tool_result label)
         | _ -> add_entry state Notice (Yojson.Basic.to_string message));
        (match string_field "reasoning_content" message with
         | Some thinking when thinking <> "" -> add_entry state Thinking thinking
         | _ -> ()))
      messages;
    if messages = [] then add_notice state "No messages.";
    touch state
  | _ -> add_error state "RPC get_messages response has no messages array"

let decrement counter =
  if counter > 0 then counter - 1 else 0

let decrement_tracked state ~follow_up =
  if follow_up then (
    if state.pending_follow_up_unacked > 0 then
      state.pending_follow_up_unacked <- state.pending_follow_up_unacked - 1;
    state.pending_follow_up <- decrement state.pending_follow_up
  ) else (
    if state.pending_steer_unacked > 0 then
      state.pending_steer_unacked <- state.pending_steer_unacked - 1;
    state.pending_steer <- decrement state.pending_steer)

let acknowledge_queued state ~follow_up =
  if follow_up then (
    if state.pending_follow_up_unacked > 0 then (
      state.pending_follow_up_unacked <- state.pending_follow_up_unacked - 1;
      state.pending_follow_up_accepted <- state.pending_follow_up_accepted + 1
    ) else state.pending_follow_up <- decrement state.pending_follow_up
  ) else (
    if state.pending_steer_unacked > 0 then (
      state.pending_steer_unacked <- state.pending_steer_unacked - 1;
      state.pending_steer_accepted <- state.pending_steer_accepted + 1
    ) else state.pending_steer <- decrement state.pending_steer)

let handle_response state record =
  let command = Option.value (string_field "command" record) ~default:"unknown" in
  match bool_field "success" record with
  | Some false ->
    add_error state (Option.value (string_field "error" record) ~default:"RPC command failed");
    (match command with
     | "prompt" ->
       state.active <- false;
       state.streaming <- false
     | "steer" -> decrement_tracked state ~follow_up:false
     | "follow_up" -> decrement_tracked state ~follow_up:true
     | "clear_queue" -> state.pending_clear <- 0
     | _ -> ());
    touch state
  | Some true -> (
    let data = match field "data" record with Some data -> data | None -> `Null in
    match command with
    | "get_state" -> apply_state state data
    | "get_messages" -> add_messages state data
    | "prompt" -> (
      match string_field "disposition" data with
      | Some "started" ->
        state.active <- true;
        state.streaming <- true;
        touch state
      | _ -> ())
    | "steer" ->
      (match string_field "disposition" data with
       | Some "queued" -> acknowledge_queued state ~follow_up:false
       | _ -> decrement_tracked state ~follow_up:false);
      touch state
    | "follow_up" ->
      (match string_field "disposition" data with
       | Some "queued" -> acknowledge_queued state ~follow_up:true
       | _ -> decrement_tracked state ~follow_up:true);
      touch state
    | "clear_queue" ->
      state.pending_clear <- 0;
      state.pending_steer <- state.pending_steer_unacked;
      state.pending_follow_up <- state.pending_follow_up_unacked;
      state.pending_steer_accepted <- 0;
      state.pending_follow_up_accepted <- 0;
      state.pending_total <- None;
      state.queued_text <- queued_text_from_json data;
      touch state
    | "compact" -> (
      match string_field "entryId" data with
      | Some entry_id -> add_notice state ("compacted: " ^ entry_id)
      | None -> ())
    | "set_name" ->
      apply_session_name state data;
      (match state.session_name with
       | Some name -> add_notice state ("session name: " ^ name)
       | None -> add_notice state "session name cleared");
      touch state
    | _ -> ())
  | None -> ()

let handle_record state record =
  match string_field "type" record with
  | Some "response" -> handle_response state record
  | Some "message_start" -> handle_message_start state record
  | Some "message_update" -> handle_message_update state record
  | Some "message_end" -> handle_message_end state record
  | Some "request_error" -> handle_request_error state record
  | Some "thinking_update" -> handle_thinking state record
  | Some "tool_call_start" -> handle_tool_call_start state record
  | Some "tool_result" -> handle_tool_result state record
  | Some "subagent_count" -> handle_subagent_count state record
  | Some "context_compacted" -> handle_compaction state record
  | Some "agent_settled" ->
    finish_message_entries state;
    List.iter (fun (_, item : string * entry) -> item.streaming <- false)
      state.active_tool_calls;
    state.active_tool_calls <- [];
    state.active <- false;
    state.streaming <- false;
    state.pending_steer <- 0;
    state.pending_follow_up <- 0;
    state.pending_steer_unacked <- 0;
    state.pending_follow_up_unacked <- 0;
    state.pending_steer_accepted <- 0;
    state.pending_follow_up_accepted <- 0;
    state.pending_clear <- 0;
    state.pending_total <- None;
    if bool_field "aborted" record = Some true then
      add_error state
        (Option.value (string_field "error" record) ~default:"generation cancelled")
    else touch state
  | _ -> ()

let with_images fields images =
  if Tui_images.is_empty images then fields
  else fields @ ["images", Tui_images.to_json images]

let prompt_request ~streaming_behavior ~id ~message ~images =
  let fields =
    ["id", `String id; "type", `String "prompt"; "message", `String message]
    @ (match streaming_behavior with
       | Some behavior -> ["streamingBehavior", `String behavior]
       | None -> [])
  in
  `Assoc (with_images fields images)

let steer_request ~id ~message ~images =
  `Assoc (with_images ["id", `String id; "type", `String "steer"; "message", `String message] images)

let follow_up_request ~id ~message ~images =
  `Assoc
    (with_images
       ["id", `String id; "type", `String "follow_up"; "message", `String message]
       images)

let clear_queue_request ~id =
  `Assoc ["id", `String id; "type", `String "clear_queue"]

let get_state_request ~id = `Assoc ["id", `String id; "type", `String "get_state"]
let get_cost_request ~id = `Assoc ["id", `String id; "type", `String "get_cost"]
let get_subagents_request ~id =
  `Assoc ["id", `String id; "type", `String "get_subagents"]
let set_name_request ~id ~name = `Assoc ["id", `String id; "type", `String "set_name"; "name", `String name]
let get_messages_request ~id = `Assoc ["id", `String id; "type", `String "get_messages"]

let compact_request ~id ~keep_user_turns =
  `Assoc
    (["id", `String id; "type", `String "compact"]
     @ (match keep_user_turns with
        | Some keep -> ["keepUserTurns", `Int keep]
        | None -> []))

let rollback_request ~id ~target_id =
  `Assoc
    ["id", `String id; "type", `String "rollback"; "targetId", `String target_id]

let split_words line =
  let length = String.length line in
  let rec skip index =
    if index < length && (line.[index] = ' ' || line.[index] = '\t' || line.[index] = '\r')
    then skip (index + 1)
    else index
  in
  let rec ending index =
    if index < length && not (line.[index] = ' ' || line.[index] = '\t' || line.[index] = '\r')
    then ending (index + 1)
    else index
  in
  let rec collect index acc =
    let index = skip index in
    if index = length then List.rev acc
    else
      let finish = ending index in
      collect finish (String.sub line index (finish - index) :: acc)
  in
  collect 0 []

let parse_slash line =
  match split_words line with
  | ["/state"] -> State
  | ["/cost"] -> Cost
  | ["/subagents"] -> Subagents
  | ["/todo"] -> Todo
  | ["/messages"] -> Messages
  | ["/compact"] -> Compact None
  | ["/compact"; value] -> (
    match int_of_string_opt value with
    | Some keep when keep >= 0 -> Compact (Some keep)
    | _ -> Invalid "keep count must be a non-negative integer")
  | ["/thinking"; "on"] -> Thinking true
  | ["/thinking"; "off"] -> Thinking false
  | ["/wrap"] -> Wrap None
  | ["/wrap"; "on"] -> Wrap (Some true)
  | ["/wrap"; "off"] -> Wrap (Some false)
  | ["/theme"] -> Theme None
  | ["/theme"; value] -> (
    match Terminal_style.parse_theme value with
    | Some theme -> Theme (Some theme)
    | None -> Invalid "invalid arguments for /theme")
  | ["/image"] -> Image_list
  | ["/image"; "clear"] -> Image_clear
  | "/image" :: "clear" :: _ -> Invalid "invalid arguments for /image"
  | "/image" :: paths when paths <> [] -> Image_add paths
  | ["/scratchpad"] -> Scratchpad
  | ["/new"] -> New
  | ["/resume"] -> Resume
  | ["/fork"] -> Fork (None, None)
  | ["/fork"; entry_id] when entry_id <> "" -> Fork (Some entry_id, None)
  | ["/fork"; entry_id; new_id] when entry_id <> "" && new_id <> "" ->
    Fork (Some entry_id, Some new_id)
  | ["/rollback"] -> Rollback None
  | ["/rollback"; target_id] when target_id <> "" -> Rollback (Some target_id)
  | ["/name"] -> Name None
  | "/name" :: words -> Name (Some (String.concat " " words))
  | ["/help"] -> Help
  | ["/quit"] -> Quit
  | command :: _ when List.mem command
                        ["/state"; "/cost"; "/subagents"; "/todo"; "/messages"; "/compact"; "/thinking"; "/wrap"; "/theme";
                         "/image"; "/scratchpad"; "/new"; "/resume"; "/fork";
                         "/rollback"; "/name"; "/help"; "/quit"] ->
    Invalid ("invalid arguments for " ^ command)
  | command :: _ -> Invalid ("unknown tui command: " ^ command)
  | [] -> Invalid "empty command"
