let ( let* ) = Result.bind

type detailed_run = Agent_loop.detailed_run = {
  reply : string option;
  tool_results : (string * string * Yojson.Basic.t option) list;
  error : string option;
}

let run_with_capability ~capability ~session_dir ~id ~prompt =
  let store = Store.jsonl ~session_dir in
  Agent_loop.run_chat ~model:capability ~store ~id ~prompt

let run ~session_dir ~id ~provider_model ~models_path ~prompt =
  let* capability = Model.load_capability ~path:models_path ~provider_model in
  run_with_capability ~capability ~session_dir ~id ~prompt

let max_turns () =
  match Sys.getenv_opt "OCAML_AGENT_MAX_TURNS" with
  | None -> Ok 20
  | Some value -> (
    match int_of_string_opt value with
    | Some turns when turns > 0 -> Ok turns
    | _ -> Error "OCAML_AGENT_MAX_TURNS must be a positive integer")

let run_tools_with_capabilities_and_callback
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
    Agent_loop.run_tools ~model:model_capability ~store ~tools ~provider_model
      ~models_path ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns
  with exn -> Error (Printexc.to_string exn)

let run_tools_with_capability_and_callback ~capability ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_capabilities_and_callback ~model_capability:capability
    ~tools:Tools.default_capability ~on_text_delta ~on_tool_result ~session_dir ~id
    ~provider_model ~models_path ~prompt

let run_tools_with_callback ~on_text_delta ~on_tool_result ~session_dir ~id ~provider_model ~models_path ~prompt =
  try
    let* capability = Model.load_capability ~path:models_path ~provider_model in
    run_tools_with_capability_and_callback ~capability ~on_text_delta ~on_tool_result
      ~session_dir ~id ~provider_model ~models_path ~prompt
  with exn -> Error (Printexc.to_string exn)

let run_tools_detailed ~session_dir ~id ~provider_model ~models_path ~prompt =
  run_tools_with_callback ~on_text_delta:(fun _ -> ())
    ~on_tool_result:(fun _ -> ()) ~session_dir ~id ~provider_model
    ~models_path ~prompt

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
