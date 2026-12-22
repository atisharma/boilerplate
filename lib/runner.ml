let ( let* ) = Result.bind

type detailed_run = {
  reply : string option;
  tool_results : (string * string * Yojson.Basic.t option) list;
  error : string option;
}

let run_with_capability ~capability ~session_dir ~id ~prompt =
  Store.with_run_lock ~session_dir ~id (fun () ->
      let* session = Store.read ~session_dir ~id in
      let* messages = Context.messages session in
      let user_message =
        { Context.role = "user"; content = `String prompt;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None }
      in
      let* reply = capability.Model.complete ~messages:(messages @ [user_message]) in
      let* _ = Store.append_turn_unlocked ~session_dir ~id ~prompt ~reply in
      Ok reply)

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
  Store.with_run_lock ~session_dir ~id (fun () ->
      let user_message =
        { Context.role = "user"; content = `String prompt;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None }
      in
      let tool_results = ref [] in
      let rec run_calls first_error = function
        | [] -> (
          match !first_error with
          | Some error -> Error error
          | None -> Ok ())
        | call :: rest -> (
          let output, details =
            match
              tools.execute_detailed ~provider_model ~models_path ~session_dir ~id ~call
            with
            | Ok (output, details) -> output, details
            | Error error ->
              if !first_error = None then first_error := Some error;
              { Tool.stdout = ""; stderr = error; exit_code = 125; truncated = false }, None
          in
          tool_results := (call.Model.id, call.Model.name, details) :: !tool_results;
          (match
             Store.append_tool_result_with_details_unlocked ~session_dir ~id
               ~tool_call_id:call.Model.id ~tool_name:call.Model.name
               ~text:(tools.output_text output) ~is_error:(output.Tool.exit_code <> 0) ~details
           with
           | Ok _ -> on_tool_result (call.Model.id, call.Model.name, details)
           | Error error ->
             if !first_error = None then first_error := Some error;
             let details =
               match details with
               | Some (`Assoc fields) ->
                 Some (`Assoc (fields @ ["error", `String error]))
               | _ -> Some (`Assoc ["error", `String error])
             in
             on_tool_result (call.Model.id, call.Model.name, details));
          run_calls first_error rest)
      in
      let rec loop first remaining =
        if remaining <= 0 then
          Error (Printf.sprintf "tool loop exceeded %d model turns" max_turns)
        else
          let* session = Store.read ~session_dir ~id in
          let* messages = Context.messages session in
          let messages = if first then messages @ [user_message] else messages in
          let* response =
            model_capability.Model.complete_detailed ~on_text_delta ~messages
              ~tools:tools.schemas
          in
          if response.Model.tool_calls = [] then (
            if first then (
              let* _ =
                Store.append_turn_unlocked ~session_dir ~id ~prompt ~reply:response.Model.text
              in
              Ok
                { reply = Some response.Model.text;
                  tool_results = List.rev !tool_results; error = None })
            else (
              let* _ =
                Store.append_message_unlocked ~session_dir ~id ~role:"assistant"
                  ~text:response.Model.text
              in
              Ok
                { reply = Some response.Model.text;
                  tool_results = List.rev !tool_results; error = None }))
          else if remaining <= 1 then
            Error (Printf.sprintf "tool loop exceeded %d model turns" max_turns)
          else (
            let* () =
              if first then (
                let* _ =
                  Store.append_message_unlocked ~session_dir ~id ~role:"user" ~text:prompt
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
              Store.append_tool_call_unlocked ~session_dir ~id
                ~text:response.Model.text ~calls
            in
            let* () = run_calls (ref None) response.Model.tool_calls in
            loop false (remaining - 1))
      in
      match loop true max_turns with
      | Ok run -> Ok run
      | Error error ->
        Ok
          { reply = None; tool_results = List.rev !tool_results; error = Some error })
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
