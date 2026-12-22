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
}

let run_chat ~model ~store ~id ~prompt =
  Store.with_capability_run_lock store ~id (fun () ->
      let* session = store.read ~id in
      let* messages = Context.messages session in
      let user_message =
        { Context.role = "user"; content = `String prompt;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None }
      in
      let* reply = model.Model.complete ~messages:(messages @ [user_message]) in
      let* _ = store.append_turn_unlocked ~id ~prompt ~reply in
      Ok reply)

let run_tools ~model ~store ~tools ~provider_model ~models_path
    ~on_text_delta ~on_tool_result ~id ~prompt ~max_turns =
  Store.with_capability_run_lock store ~id (fun () ->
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
              tools.execute_detailed ~provider_model ~models_path
                ~session_dir:store.Store.session_dir ~id ~call
            with
            | Ok (output, details) -> output, details
            | Error error ->
              if !first_error = None then first_error := Some error;
              { Tool.stdout = ""; stderr = error; exit_code = 125; truncated = false }, None
          in
          tool_results := (call.Model.id, call.Model.name, details) :: !tool_results;
          (match
             store.append_tool_result_with_details_unlocked ~id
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
          let* session = store.read ~id in
          let* messages = Context.messages session in
          let messages = if first then messages @ [user_message] else messages in
          let* response =
            model.Model.complete_detailed ~on_text_delta ~messages
              ~tools:tools.schemas
          in
          if response.Model.tool_calls = [] then (
            if first then (
              let* _ =
                store.append_turn_unlocked ~id ~prompt ~reply:response.Model.text
              in
              Ok
                { reply = Some response.Model.text;
                  tool_results = List.rev !tool_results; error = None })
            else (
              let* _ =
                store.append_message_unlocked ~id ~role:"assistant"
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
            let* () = run_calls (ref None) response.Model.tool_calls in
            loop false (remaining - 1))
      in
      match loop true max_turns with
      | Ok run -> Ok run
      | Error error ->
        Ok
          { reply = None; tool_results = List.rev !tool_results; error = Some error })
