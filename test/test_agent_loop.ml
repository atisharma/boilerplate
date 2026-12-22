module Agent_loop = Ocaml_agent.Agent_loop
module Store = Ocaml_agent.Store
module Context = Ocaml_agent.Context
module Model = Ocaml_agent.Model
module Tool = Ocaml_agent.Tool
module Tools = Ocaml_agent.Tools

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-loop-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let injected_model_config : Model.config =
  { Model.provider = "injected";
    model_id = "model";
    base_url = "http://127.0.0.1";
    host = "127.0.0.1";
    port = 9;
    addresses = ["127.0.0.1"];
    api_key = None }

let injected_model_capability ~responses ~completions ~received_schemas ~received_messages :
    Model.capability =
  { Model.config = injected_model_config;
    complete = (fun ~messages:_ -> Error "unexpected complete");
    complete_detailed =
      (fun ~on_text_delta ~messages ~tools ->
        completions := !completions + 1;
        received_schemas := tools :: !received_schemas;
        received_messages := messages :: !received_messages;
        match !responses with
        | [] -> failwith "unexpected model turn"
        | response :: rest ->
          responses := rest;
          if response.Model.text <> "" then on_text_delta response.Model.text;
          Ok response) }

let injected_tool_schema = `Assoc ["name", `String "injected"]

let injected_tools_capability ~execute_detailed : Agent_loop.tool_capability =
  { Agent_loop.schemas = [injected_tool_schema];
    execute_detailed;
    output_text = (fun output -> "injected:" ^ Tools.output_text output) }

let roles messages =
  List.map (fun message -> message.Context.role) messages

let tool_messages messages =
  List.filter (fun message -> message.Context.role = "toolResult") messages

let test_run_chat_success () =
  with_temp_dir (fun directory ->
      let id = "chat-success" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let _ = ok (store.append_message ~id ~role:"user" ~text:"before") in
      let received = ref [] in
      let model : Model.capability =
        { Model.config = injected_model_config;
          complete =
            (fun ~messages ->
              received := messages;
              Ok "chat reply");
          complete_detailed =
            (fun ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed") }
      in
      let reply = ok (Agent_loop.run_chat ~model ~store ~id ~prompt:"hello") in
      assert (reply = "chat reply");
      assert (roles !received = ["user"; "user"]);
      let contents =
        List.map
          (fun message -> Yojson.Basic.to_string message.Context.content)
          !received
      in
      assert (List.exists (fun text -> contains text "before") contents);
      assert (List.exists (fun text -> contains text "hello") contents);
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert (roles messages = ["user"; "user"; "assistant"]);
      let final = List.nth messages 2 in
      assert (contains (Yojson.Basic.to_string final.Context.content) "chat reply"))

let test_run_tools_injected_capabilities_success () =
  with_temp_dir (fun directory ->
      let id = "tools-success" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let call_1 =
        { Model.id = "call-1"; name = "injected";
          arguments = `Assoc ["query", `String "one"] }
      in
      let call_2 =
        { Model.id = "call-2"; name = "injected";
          arguments = `Assoc ["query", `String "two"] }
      in
      let responses =
        ref
          [ { Model.text = "working"; tool_calls = [call_1; call_2] };
            { Model.text = "final reply"; tool_calls = [] } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let forwarded = ref [] in
      let details_1 = `Assoc ["responseId", `String "details-1"] in
      let details_2 = `Assoc ["responseId", `String "details-2"] in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~provider_model ~models_path ~session_dir ~id ~call ->
              forwarded :=
                (provider_model, models_path, session_dir, id, call) :: !forwarded;
              let details =
                if call.Model.id = "call-1" then details_1 else details_2
              in
              Ok
                ({ Tool.stdout = "tool output " ^ call.Model.id; stderr = "";
                   exit_code = 0; truncated = false },
                 Some details))
      in
      let callbacks = ref [] in
      let deltas = ref [] in
      let run =
        ok
          (Agent_loop.run_tools ~model ~store ~tools
             ~provider_model:"injected/provider" ~models_path:"injected-models.json"
             ~on_text_delta:(fun text -> deltas := text :: !deltas)
             ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
             ~id ~prompt:"go" ~max_turns:5)
      in
      assert (!completions = 2);
      assert
        (List.rev !received_schemas = [[injected_tool_schema]; [injected_tool_schema]]);
      assert
        (List.rev !received_messages
         |> List.map roles
         = [["user"]; ["user"; "assistant"; "toolResult"; "toolResult"]]);
      assert
        (List.rev !forwarded
         = [("injected/provider", "injected-models.json", directory, id, call_1);
            ("injected/provider", "injected-models.json", directory, id, call_2)]);
      assert
        (List.rev !callbacks
         = [("call-1", "injected", Some details_1);
            ("call-2", "injected", Some details_2)]);
      assert (List.rev !deltas = ["working"; "final reply"]);
      assert (run.Agent_loop.reply = Some "final reply");
      assert (run.Agent_loop.error = None);
      assert
        (run.Agent_loop.tool_results
         = [("call-1", "injected", Some details_1);
            ("call-2", "injected", Some details_2)]);
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert
        (roles messages
         = ["user"; "assistant"; "toolResult"; "toolResult"; "assistant"]);
      let results = tool_messages messages in
      assert (List.length results = 2);
      assert
        (List.map (fun message -> message.Context.details) results
         = [Some details_1; Some details_2]);
      let first_text =
        Yojson.Basic.to_string (List.hd results).Context.content
      in
      let second_text =
        Yojson.Basic.to_string (List.nth results 1).Context.content
      in
      assert (contains first_text "injected:tool output call-1");
      assert (contains second_text "injected:tool output call-2"))

let test_run_tools_tool_error_stops_loop () =
  with_temp_dir (fun directory ->
      let id = "tools-error" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let tool_call =
        { Model.id = "call-1"; name = "injected"; arguments = `Assoc [] }
      in
      let responses = ref [{ Model.text = ""; tool_calls = [tool_call] }] in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let executions = ref 0 in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              executions := !executions + 1;
              Error "injected tool failure")
      in
      let callbacks = ref [] in
      let run =
        ok
          (Agent_loop.run_tools ~model ~store ~tools
             ~provider_model:"injected/provider" ~models_path:"injected-models.json"
             ~on_text_delta:(fun _ -> ())
             ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
             ~id ~prompt:"go" ~max_turns:5)
      in
      assert (!completions = 1);
      assert (!executions = 1);
      assert (List.rev !received_schemas = [[injected_tool_schema]]);
      assert (run.Agent_loop.reply = None);
      assert (run.Agent_loop.error = Some "injected tool failure");
      assert (run.Agent_loop.tool_results = [("call-1", "injected", None)]);
      assert (List.rev !callbacks = [("call-1", "injected", None)]);
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert (roles messages = ["user"; "assistant"; "toolResult"]);
      let results = tool_messages messages in
      assert (List.length results = 1);
      let text = Yojson.Basic.to_string (List.hd results).Context.content in
      assert (contains text "injected tool failure");
      assert (contains text "[exit 125]"))

let test_run_tools_max_turns_guard () =
  with_temp_dir (fun directory ->
      let id = "tools-max-turns" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let response id =
        { Model.text = "";
          tool_calls =
            [{ Model.id = id; name = "injected"; arguments = `Assoc [] }] }
      in
      let responses = ref [response "call-1"; response "call-2"; response "call-3"] in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let executions = ref 0 in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call ->
              executions := !executions + 1;
              Ok
                ({ Tool.stdout = "output " ^ call.Model.id; stderr = "";
                   exit_code = 0; truncated = false },
                 None))
      in
      let callbacks = ref [] in
      let run =
        ok
          (Agent_loop.run_tools ~model ~store ~tools
             ~provider_model:"injected/provider" ~models_path:"injected-models.json"
             ~on_text_delta:(fun _ -> ())
             ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
             ~id ~prompt:"go" ~max_turns:3)
      in
      assert (!completions = 3);
      assert (!executions = 2);
      assert (List.length !received_messages = 3);
      assert (run.Agent_loop.reply = None);
      assert (run.Agent_loop.error = Some "tool loop exceeded 3 model turns");
      assert
        (List.map (fun (id, _, _) -> id) run.Agent_loop.tool_results
         = ["call-1"; "call-2"]);
      assert (List.length run.Agent_loop.tool_results = 2);
      assert
        (List.map (fun (id, _, _) -> id) (List.rev !callbacks)
         = ["call-1"; "call-2"]);
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert
        (roles messages
         = ["user"; "assistant"; "toolResult"; "assistant"; "toolResult"]))

let () =
  test_run_chat_success ();
  test_run_tools_injected_capabilities_success ();
  test_run_tools_tool_error_stops_loop ();
  test_run_tools_max_turns_guard ();
  print_endline "test_agent_loop: ok"
