let ( let* ) = Result.bind

type detailed_run = Agent_loop.detailed_run = {
  reply : string option;
  tool_results : (string * string * Yojson.Basic.t option) list;
  error : string option;
  usage : Model.usage;
  model_calls : int;
}

let run_with_capability_with_system_prompt ~system_prompt ~capability ~session_dir ~id ~prompt =
  let store = Store.jsonl ~session_dir in
  Agent_loop.run_chat_with_system_prompt ~system_prompt ~model:capability ~store ~id ~prompt

let run_with_capability ~capability ~session_dir ~id ~prompt =
  run_with_capability_with_system_prompt ~system_prompt:"" ~capability ~session_dir ~id ~prompt

let run_selected_with_system_prompt ~system_prompt ~profile ~thinking ~session_dir ~id
    ~provider_model ~models_path ~prompt =
  let* loaded =
    Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
  in
  let store = Store.jsonl ~session_dir in
  Agent_loop.run_chat_with_system_prompt_and_metadata ~system_prompt
    ~metadata:loaded.Model.effective.metadata ~model:loaded.Model.capability ~store ~id ~prompt

let run_with_system_prompt ~system_prompt ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_selected_with_system_prompt ~system_prompt ~profile:None ~thinking:None
    ~session_dir ~id ~provider_model ~models_path ~prompt

let run_selected ~profile ~thinking ~session_dir ~id ~provider_model ~models_path ~prompt =
  let* system_prompt = Prompt_runtime.load () in
  run_selected_with_system_prompt ~system_prompt ~profile ~thinking ~session_dir ~id
    ~provider_model ~models_path ~prompt

let run ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_selected_with_system_prompt ~system_prompt:"" ~profile:None ~thinking:None
    ~session_dir ~id ~provider_model ~models_path ~prompt

let max_turns () =
  match Sys.getenv_opt "OCAML_AGENT_MAX_TURNS" with
  | None -> Ok 20
  | Some value -> (
    match int_of_string_opt value with
    | Some turns when turns > 0 -> Ok turns
    | _ -> Error "OCAML_AGENT_MAX_TURNS must be a positive integer")

let rec run_tools_with_capabilities_and_metadata ~metadata
    ~(model_capability : Model.capability) ~(tools : Tools.capability)
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_capabilities_and_system_prompt_and_metadata ~system_prompt:"" ~metadata
    ~model_capability ~tools ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model
    ~models_path ~prompt

and run_tools_with_capabilities_and_system_prompt_and_metadata ~system_prompt ~metadata
    ~(model_capability : Model.capability) ~(tools : Tools.capability)
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  try
    let* max_turns = max_turns () in
    let store = Store.jsonl ~session_dir in
    let tools =
      { Agent_loop.schemas = tools.Tools.schemas;
        execute_detailed = tools.Tools.execute_detailed;
        output_text = tools.Tools.output_text }
    in
    Agent_loop.run_tools_with_system_prompt_and_metadata ~system_prompt ~metadata
      ~model:model_capability ~store ~tools ~provider_model ~models_path ~on_text_delta
      ~on_tool_result ~id ~prompt ~max_turns
  with exn -> Error (Printexc.to_string exn)

let run_tools_with_capabilities_and_system_prompt_and_metadata_and_compaction_callback
    ~system_prompt ~metadata ~(model_capability : Model.capability) ~(tools : Tools.capability)
    ~on_context_compacted ~on_text_delta ~on_tool_result ~session_dir ~id
    ~provider_model ~models_path ~prompt =
  try
    let* max_turns = max_turns () in
    let store = Store.jsonl ~session_dir in
    let tools =
      { Agent_loop.schemas = tools.Tools.schemas;
        execute_detailed = tools.Tools.execute_detailed;
        output_text = tools.Tools.output_text }
    in
    Agent_loop.run_tools_with_system_prompt_and_metadata_and_compaction_callback
      ~system_prompt ~metadata ~model:model_capability ~store ~tools
      ~provider_model ~models_path ~on_text_delta ~on_tool_result
      ~on_context_compacted ~id ~prompt ~max_turns
  with exn -> Error (Printexc.to_string exn)

let run_tools_with_capabilities_and_callback
    ~(model_capability : Model.capability) ~(tools : Tools.capability)
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_capabilities_and_metadata ~metadata:None ~model_capability ~tools
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_with_capabilities_and_callback_with_system_prompt ~system_prompt
    ~(model_capability : Model.capability) ~(tools : Tools.capability)
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_capabilities_and_system_prompt_and_metadata ~system_prompt ~metadata:None
    ~model_capability ~tools ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model
    ~models_path ~prompt

let run_tools_with_capability_and_callback ~capability ~on_text_delta ~on_tool_result
    ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_capabilities_and_callback ~model_capability:capability
    ~tools:Tools.default_capability ~on_text_delta ~on_tool_result ~session_dir ~id
    ~provider_model ~models_path ~prompt

let run_tools_with_capability_and_callback_with_system_prompt ~system_prompt ~capability
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_capabilities_and_callback_with_system_prompt ~system_prompt
    ~model_capability:capability ~tools:Tools.default_capability ~on_text_delta
    ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_with_options_and_system_prompt ~system_prompt ~profile ~thinking
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  try
    let* loaded =
      Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
    in
    run_tools_with_capabilities_and_system_prompt_and_metadata ~system_prompt
      ~metadata:(Some loaded.Model.effective.metadata)
      ~model_capability:loaded.Model.capability ~tools:Tools.default_capability
      ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt
  with exn -> Error (Printexc.to_string exn)

let run_tools_with_thinking_and_compaction_callbacks_and_system_prompt
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~profile ~thinking
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  try
    let* max_turns = max_turns () in
    let* loaded =
      Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
    in
    let store = Store.jsonl ~session_dir in
    let tools =
      { Agent_loop.schemas = Tools.default_capability.Tools.schemas;
        execute_detailed = Tools.default_capability.Tools.execute_detailed;
        output_text = Tools.default_capability.Tools.output_text }
    in
    Agent_loop.run_tools_with_thinking_and_compaction_callbacks
      ~on_thinking_delta ~on_context_compacted ~system_prompt
      ~metadata:(Some loaded.Model.effective.metadata)
      ~model:loaded.Model.capability ~store ~tools ~provider_model ~models_path
      ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns
  with exn -> Error (Printexc.to_string exn)

let run_tools_with_thinking_and_compaction_callbacks_and_system_prompt_content_and_queue_drain
    ~drain_queues ~on_thinking_delta ~on_context_compacted ~system_prompt ~profile ~thinking
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path
    ~prompt_content =
  try
    let* max_turns = max_turns () in
    let* loaded =
      Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
    in
    let store = Store.jsonl ~session_dir in
    let tools =
      { Agent_loop.schemas = Tools.default_capability.Tools.schemas;
        execute_detailed = Tools.default_capability.Tools.execute_detailed;
        output_text = Tools.default_capability.Tools.output_text }
    in
    Agent_loop.run_tools_with_thinking_and_compaction_callbacks_content_and_queue_drain
      ~drain_queues ~on_thinking_delta ~on_context_compacted ~system_prompt
      ~metadata:(Some loaded.Model.effective.metadata)
      ~model:loaded.Model.capability ~store ~tools ~provider_model ~models_path
      ~on_text_delta ~on_tool_result ~id ~prompt_content ~max_turns
  with exn -> Error (Printexc.to_string exn)

let run_tools_with_thinking_and_compaction_callbacks_and_system_prompt_content
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~profile ~thinking
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path
    ~prompt_content =
  run_tools_with_thinking_and_compaction_callbacks_and_system_prompt_content_and_queue_drain
    ~drain_queues:(fun ~include_follow_up:_ ~final_turn:_ ~append:_ () -> Ok false)
    ~on_thinking_delta ~on_context_compacted ~system_prompt ~profile ~thinking
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path
    ~prompt_content

let run_tools_with_thinking_callback_and_system_prompt ~on_thinking_delta ~system_prompt
    ~profile ~thinking ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model
    ~models_path ~prompt =
  run_tools_with_thinking_and_compaction_callbacks_and_system_prompt
    ~on_thinking_delta ~on_context_compacted:(fun _ -> ()) ~system_prompt ~profile
    ~thinking ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model
    ~models_path ~prompt

let run_tools_with_options_and_system_prompt_and_compaction_callback
    ~system_prompt ~profile ~thinking ~on_context_compacted ~on_text_delta
    ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  try
    let* loaded =
      Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
    in
    run_tools_with_capabilities_and_system_prompt_and_metadata_and_compaction_callback
      ~system_prompt ~metadata:(Some loaded.Model.effective.metadata)
      ~model_capability:loaded.Model.capability ~tools:Tools.default_capability
      ~on_context_compacted ~on_text_delta ~on_tool_result ~session_dir ~id
      ~provider_model ~models_path ~prompt
  with exn -> Error (Printexc.to_string exn)

let run_tools_with_options ~profile ~thinking ~on_text_delta ~on_tool_result ~session_dir
    ~id ~provider_model ~models_path ~prompt =
  let* system_prompt = Prompt_runtime.load () in
  run_tools_with_options_and_system_prompt ~system_prompt ~profile ~thinking ~on_text_delta
    ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_with_callback ~on_text_delta ~on_tool_result ~session_dir ~id
    ~provider_model ~models_path ~prompt =
  run_tools_with_options_and_system_prompt ~system_prompt:"" ~profile:None ~thinking:None
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_with_callback_with_system_prompt ~system_prompt ~on_text_delta ~on_tool_result
    ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_options_and_system_prompt ~system_prompt ~profile:None ~thinking:None
    ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_detailed_with_options_and_system_prompt ~system_prompt ~profile ~thinking
    ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_options_and_system_prompt ~system_prompt ~profile ~thinking
    ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ()) ~session_dir ~id
    ~provider_model ~models_path ~prompt

let run_tools_detailed_with_options ~profile ~thinking ~session_dir ~id ~provider_model
    ~models_path ~prompt =
  run_tools_with_options ~profile ~thinking ~on_text_delta:(fun _ -> ())
    ~on_tool_result:(fun _ -> ()) ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_detailed_with_system_prompt ~system_prompt ~session_dir ~id ~provider_model
    ~models_path ~prompt =
  run_tools_with_callback_with_system_prompt ~system_prompt ~on_text_delta:(fun _ -> ())
    ~on_tool_result:(fun _ -> ()) ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_detailed ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_detailed_with_options_and_system_prompt ~system_prompt:"" ~profile:None
    ~thinking:None ~session_dir ~id ~provider_model ~models_path ~prompt

let run_tools_with_system_prompt ~system_prompt ~session_dir ~id ~provider_model ~models_path
    ~prompt =
  match run_tools_detailed_with_system_prompt ~system_prompt ~session_dir ~id
    ~provider_model ~models_path ~prompt with
  | Error error -> Error error
  | Ok run -> (
    match run.error with
    | Some error -> Error error
    | None -> (
      match run.reply with
      | Some reply -> Ok reply
      | None -> Error "tool run ended without a reply"))

let run_tools ~session_dir ~id ~provider_model ~models_path ~prompt =
  match run_tools_detailed ~session_dir ~id ~provider_model ~models_path ~prompt with
  | Error error -> Error error
  | Ok run -> (
    match run.error with
    | Some error -> Error error
    | None -> (
      match run.reply with
      | Some reply -> Ok reply
      | None -> Error "tool run ended without a reply"))
