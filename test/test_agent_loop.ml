module Agent_loop = Boilerplate.Agent_loop
module Store = Boilerplate.Store
module Context = Boilerplate.Context
module Content = Boilerplate.Content
module Model = Boilerplate.Model
module Tool = Boilerplate.Tool
module Tools = Boilerplate.Tools
module Session = Boilerplate.Session

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-loop-test" "" in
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

let read_file path =
  let channel = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
      really_input_string channel (in_channel_length channel))

let write_text path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () ->
      output_string channel text)

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    f

let with_auto_compact_env enabled percent keep f =
  with_env "BOILERPLATE_AUTO_COMPACT" (Some enabled) (fun () ->
    with_env "BOILERPLATE_AUTO_COMPACT_PERCENT" (Some percent) (fun () ->
      with_env "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS" (Some keep) f))

let injected_model_config : Model.config =
  { Model.provider = "injected";
    model_id = "model";
    base_url = "http://127.0.0.1";
    host = "127.0.0.1";
    port = 9;
    addresses = ["127.0.0.1"];
    api_key = None;
    context_window = None;
    supports_images = true; cost = None }

let is_compaction_summary_request messages =
  List.exists
    (fun message ->
      contains (Yojson.Basic.to_string message.Context.content)
        "<draft_summary>")
    messages

let injected_model_capability ~responses ~completions ~received_schemas ~received_messages :
    Model.capability =
  let complete_detailed ~on_text_delta ~messages ~tools =
    if is_compaction_summary_request messages then
      Error "summary model not configured"
    else (
      completions := !completions + 1;
      received_schemas := tools :: !received_schemas;
      received_messages := messages :: !received_messages;
      match !responses with
      | [] -> failwith "unexpected model turn"
      | response :: rest ->
        responses := rest;
        if response.Model.text <> "" then on_text_delta response.Model.text;
        Ok response)
  in
  let complete_detailed_with_thinking ~on_thinking_delta ~on_text_delta ~messages ~tools =
    match complete_detailed ~on_text_delta ~messages ~tools with
    | Error error -> Error error
    | Ok response ->
      (match response.Model.thinking with
       | Some thinking when thinking <> "" -> on_thinking_delta thinking
       | _ -> ());
      Ok response
  in
  { Model.config = injected_model_config;
    complete = (fun ~messages:_ -> Error "unexpected complete");
    complete_detailed; complete_detailed_with_thinking }

let chat_capability config received =
  { Model.config = config;
    complete =
      (fun ~messages ->
        received := messages;
        Ok "chat reply");
    complete_detailed =
      (fun ~on_text_delta:_ ~messages:_ ~tools:_ ->
        Error "unexpected complete_detailed");
    complete_detailed_with_thinking =
      (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
        Error "unexpected complete_detailed_with_thinking") }

let seed_long_conversation store id =
  List.iteri
    (fun index (role, text) ->
      let _ =
        ok
          (store.Store.append_message ~id ~role
             ~text:(text ^ String.make 240 (Char.chr (Char.code 'a' + index))))
      in
      ())
    ["user", "first"; "assistant", "answer one";
     "user", "second"; "assistant", "answer two"]

let chat_compaction_case_with_options ~system_prompt ~keep ~context_window
    ~auto_compact =
  with_temp_dir (fun directory ->
      with_auto_compact_env auto_compact "50" keep (fun () ->
          let id = "chat-compaction" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation store id;
          let received = ref [] in
          let config =
            { injected_model_config with Model.context_window = context_window }
          in
          let model = chat_capability config received in
          let _ =
            ok
              (Agent_loop.run_chat_with_system_prompt ~system_prompt ~model ~store
                 ~id ~prompt:"current")
          in
          let session = ok (store.read ~id) in
          session, !received))

let chat_compaction_case ~context_window ~auto_compact =
  chat_compaction_case_with_options ~system_prompt:"" ~keep:"1" ~context_window
    ~auto_compact

(* A ~275k-token estimate sits above a 256000-token cap but below the
   uncapped 85% threshold (850000) for a 1,000,000-token window. *)
let chat_compaction_case_with_max_tokens ~context_window ~max_tokens =
  with_temp_dir (fun directory ->
      with_env "BOILERPLATE_AUTO_COMPACT" (Some "true") (fun () ->
        with_env "BOILERPLATE_AUTO_COMPACT_PERCENT" (Some "85") (fun () ->
          with_env "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS" (Some "1") (fun () ->
            with_env "BOILERPLATE_AUTO_COMPACT_MAX_TOKENS" max_tokens (fun () ->
                let id = "chat-compaction-cap" in
                let store = Store.jsonl ~session_dir:directory in
                let _ = ok (store.create ~id ~cwd:"/tmp/work") in
                seed_long_conversation store id;
                let received = ref [] in
                let config =
                  { injected_model_config with Model.context_window }
                in
                let model = chat_capability config received in
                let _ =
                  ok
                    (Agent_loop.run_chat_with_system_prompt
                       ~system_prompt:(String.make 1_100_000 's') ~model ~store
                       ~id ~prompt:"current")
                in
                let session = ok (store.read ~id) in
                session, !received)))))

let injected_tool_schema = `Assoc ["name", `String "injected"]

let injected_tools_capability ~execute_detailed : Agent_loop.tool_capability =
  { Agent_loop.schemas = [injected_tool_schema];
    execute_detailed;
    output_text = (fun output -> "injected:" ^ Tools.output_text output) }

let compact_tools_capability ~execute_detailed : Agent_loop.tool_capability =
  { Agent_loop.schemas = Tools.schemas;
    execute_detailed;
    output_text = Tools.output_text }

let make_test_queue_drain steering follow_up delivered =
  fun ~include_follow_up ~final_turn ~append () ->
    let from_steering = !steering <> [] in
    let selected =
      if from_steering then !steering
      else if include_follow_up then !follow_up
      else []
    in
    let rec deliver = function
      | [] -> Ok ()
      | content :: rest -> (
        match append content with
        | Error error -> Error error
        | Ok () ->
          if from_steering then steering := List.tl !steering
          else follow_up := List.tl !follow_up;
          delivered := !delivered @ [content];
          deliver rest)
    in
    if final_turn then Ok (selected <> [])
    else
      match deliver selected with
      | Error error -> Error error
      | Ok () -> Ok (selected <> [])

let roles messages =
  List.map (fun message -> message.Context.role) messages

let tool_messages messages =
  List.filter (fun message -> message.Context.role = "toolResult") messages

let test_text_content text =
  `List [`Assoc ["type", `String "text"; "text", `String text]]

let test_message role content =
  { Context.role = role; content; tool_call_id = None; tool_name = None;
    tool_calls = []; details = None; thinking = None }

let test_message_text message =
  match Content.text (`Assoc ["content", message.Context.content]) with
  | Ok text -> text
  | Error error -> failwith error

let text_blocks message =
  match message.Context.content with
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
  | `String text -> [text]
  | _ -> []

let test_replay_summary_does_not_change_token_estimate () =
  let base = test_message "toolResult" (test_text_content "raw") in
  let with_details =
    { base with Context.details = Some (`Assoc ["entryId", `String "e"]) }
  in
  let with_replay =
    { with_details with
      Context.details =
        Some
          (`Assoc
             ["entryId", `String "e";
              "replaySummary", `String "compact summary"]) }
  in
  assert
    (Agent_loop.estimate_tokens [with_details]
     = Agent_loop.estimate_tokens [with_replay]);
  let replay_only =
    { base with
      Context.details =
        Some (`Assoc ["replaySummary", `String "compact summary"]) }
  in
  assert (Agent_loop.estimate_tokens [base] = Agent_loop.estimate_tokens [replay_only])

let test_compact_old_tool_results_preserves_metadata_and_recent_turns () =
  let details =
    `Assoc
      ["summary", `String "old concise summary";
       "entryId", `String ".boilerplate-results/old.txt"]
  in
  let old_summary =
    { (test_message "toolResult" (test_text_content "ignored raw output")) with
      tool_call_id = Some "old-summary"; tool_name = Some "shell";
      details = Some details }
  in
  let old_fallback =
    { (test_message "toolResult"
         (test_text_content "first line\nsecond line")) with
      tool_call_id = Some "old-fallback"; tool_name = Some "read_file";
      details = Some (`Assoc ["summary", `String ""]) }
  in
  let assistant =
    { (test_message "assistant" (test_text_content "old answer")) with
      thinking = Some "keep this reasoning" }
  in
  let recent_tool =
    { (test_message "toolResult" (test_text_content "recent raw output")) with
      tool_call_id = Some "recent"; tool_name = Some "shell" }
  in
  let messages =
    [ test_message "user" (`String "u1"); old_summary; old_fallback; assistant;
      test_message "user" (`String "u2"); recent_tool;
      test_message "user" (`String "u3"); test_message "user" (`String "u4") ]
  in
  let compacted = Context.compact_old_tool_results ~keep_recent_turns:3 messages in
  assert (List.length compacted = List.length messages);
  let old_summary' = List.nth compacted 1 in
  let old_fallback' = List.nth compacted 2 in
  assert (test_message_text old_summary' = "old concise summary");
  assert (test_message_text old_fallback' = "read_file: first line");
  assert (String.length (test_message_text old_summary') <= 300);
  assert (old_summary'.Context.tool_call_id = Some "old-summary");
  assert (old_summary'.Context.tool_name = Some "shell");
  assert (old_summary'.Context.details = Some details);
  assert (List.nth compacted 3 = assistant);
  assert ((List.nth compacted 3).Context.thinking = Some "keep this reasoning");
  List.iteri
    (fun index message ->
      if index >= 4 then assert (List.nth compacted index = message))
    messages

let test_compact_old_tool_results_with_short_history () =
  let old =
    { (test_message "toolResult" (test_text_content "raw")) with
      tool_call_id = Some "old"; tool_name = Some "shell";
      details = Some (`Assoc ["summary", `String "short old summary"]) }
  in
  let messages =
    [old; test_message "user" (`String "u1"); test_message "user" (`String "u2")]
  in
  let compacted = Context.compact_old_tool_results ~keep_recent_turns:3 messages in
  assert (test_message_text (List.hd compacted) = "short old summary");
  assert (List.nth compacted 1 = List.nth messages 1);
  assert (List.nth compacted 2 = List.nth messages 2)

let test_compact_old_tool_results_clips_multibyte_summary () =
  let accented = String.concat "" (List.init 400 (fun _ -> "\xE2\x80\xAC")) in
  let old =
    { (test_message "toolResult" (test_text_content "raw")) with
      tool_call_id = Some "old"; tool_name = Some "shell";
      details = Some (`Assoc ["summary", `String ("shell " ^ accented ^ " (ok)")]) }
  in
  let compacted = Context.compact_old_tool_results ~keep_recent_turns:3 [ old ] in
  let text = test_message_text (List.hd compacted) in
  assert (Boilerplate.Util.utf8_length text <= 300);
  assert (String.ends_with ~suffix:"..." text);
  assert (contains text "shell ");
  assert (not (contains text "raw"))

let test_agent_loop_compacts_old_tool_results_only_for_model () =
  with_temp_dir (fun directory ->
      let id = "old-tool-projection" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let reasoning = "assistant reasoning stays replayed" in
      let details =
        `Assoc
          ["summary", `String "old model summary";
           "entryId", `String ".boilerplate-results/old.txt"]
      in
      let _ =
        ok
          (store.with_run_lock ~id (fun () ->
               let _ =
                 ok (store.append_message_unlocked ~id ~role:"user" ~text:"u1")
               in
               let _ =
                 ok
                   (store.append_tool_result_with_details_unlocked ~id
                      ~tool_call_id:"old-call" ~tool_name:"shell"
                      ~text:"OLD RAW CONTENT" ~is_error:false
                      ~details:(Some details))
               in
               let _ =
                 ok
                   (store.append_message_with_thinking_unlocked ~id
                      ~role:"assistant" ~text:"old answer"
                      ~thinking:(Some reasoning))
               in
               let append_user text =
                 let _ = ok (store.append_message_unlocked ~id ~role:"user" ~text) in
                 ()
               in
               append_user "u2";
               let _ =
                 ok
                   (store.append_tool_result_with_details_unlocked ~id
                      ~tool_call_id:"recent-call" ~tool_name:"shell"
                      ~text:"RECENT RAW CONTENT" ~is_error:false ~details:None)
               in
               append_user "u3";
               append_user "u4";
               Ok ()))
      in
      let received = ref [] in
      let model = chat_capability injected_model_config received in
      let _ = ok (Agent_loop.run_chat ~model ~store ~id ~prompt:"current") in
      let old_results =
        List.filter
          (fun message ->
            message.Context.tool_call_id = Some "old-call")
          !received
      in
      assert (List.length old_results = 1);
      let old_result = List.hd old_results in
      assert (contains (test_message_text old_result) "old model summary");
      assert (not (contains (test_message_text old_result) "OLD RAW CONTENT"));
      assert (old_result.Context.details = Some details);
      let recent_results =
        List.filter
          (fun message ->
            message.Context.tool_call_id = Some "recent-call")
          !received
      in
      assert (List.length recent_results = 1);
      assert
        (contains
           (test_message_text (List.hd recent_results))
           "RECENT RAW CONTENT");
      assert
        (List.exists
           (fun message -> message.Context.thinking = Some reasoning)
           !received);
      let durable = ok (Context.messages (ok (store.read ~id))) in
      let durable_old =
        List.find
          (fun message -> message.Context.tool_call_id = Some "old-call")
          durable
      in
      assert (contains (test_message_text durable_old) "OLD RAW CONTENT");
      assert (durable_old.Context.details = Some details))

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
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed");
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

let test_run_chat_system_prompt_is_first_and_not_durable () =
  with_temp_dir (fun directory ->
      let id = "chat-system" in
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
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed");
          complete_detailed =
            (fun ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed") }
      in
      let reply =
        ok
          (Agent_loop.run_chat_with_system_prompt ~system_prompt:"ephemeral chat system"
             ~model ~store ~id ~prompt:"hello")
      in
      assert (reply = "chat reply");
      assert (roles !received = ["system"; "user"; "user"]);
      let first = List.hd !received in
      assert (first.Context.content = `String "ephemeral chat system");
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert (roles messages = ["user"; "user"; "assistant"]);
      assert (not (List.exists (fun message -> message.Context.role = "system") messages));
      assert
        (not
           (contains (read_file (Store.session_path directory id))
              "ephemeral chat system")))

let test_run_tools_system_prompt_is_first_on_every_turn () =
  with_temp_dir (fun directory ->
      let id = "tools-system" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let call =
        { Model.argument_error = None; Model.id = "call-system"; name = "injected"; arguments = `Assoc [] }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [call];
              usage = Model.empty_usage; finish_reason = None };
            { Model.text = "done"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Ok
                ({ Tool.stdout = "output"; stderr = ""; exit_code = 0;
                   truncated = false },
                 None))
      in
      let run =
        ok
          (Agent_loop.run_tools_with_system_prompt ~system_prompt:"ephemeral tools system"
             ~model ~store ~tools ~provider_model:"injected/provider"
             ~models_path:"models.json" ~on_text_delta:(fun _ -> ())
             ~on_tool_result:(fun _ -> ()) ~id ~prompt:"go" ~max_turns:5)
      in
      assert (run.Agent_loop.reply = Some "done");
      assert (!completions = 2);
      let turns = List.rev !received_messages in
      assert (List.length turns = 2);
      List.iter
        (fun messages ->
          assert (roles messages |> List.hd = "system");
          assert
            (List.fold_left
               (fun count message ->
                 if message.Context.role = "system" then count + 1 else count)
               0 messages = 1))
        turns;
      assert (roles (List.nth turns 0) = ["system"; "user"]);
      assert
        (roles (List.nth turns 1)
        = ["system"; "user"; "assistant"; "toolResult"]);
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert
        (roles messages = ["user"; "assistant"; "toolResult"; "assistant"]);
      assert
        (not
           (contains (read_file (Store.session_path directory id))
              "ephemeral tools system")))

let test_tool_result_summary_is_persisted_for_replay () =
  with_temp_dir (fun directory ->
      let id = "summary-replay" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let call =
        { Model.argument_error = None; Model.id = "call-summary"; name = "shell";
          arguments = `Assoc ["command", `String "printf hello"] }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [call];
              usage = Model.empty_usage; finish_reason = None };
            { Model.text = "done"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let model =
        injected_model_capability ~responses ~completions:(ref 0)
          ~received_schemas:(ref []) ~received_messages:(ref [])
      in
      let tools =
        compact_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Ok
                ({ Tool.stdout = "hello\n"; stderr = ""; exit_code = 0;
                   truncated = false },
                 Some (`Assoc ["entryId", `String "e"])))
      in
      let _ =
        ok
          (Agent_loop.run_tools_with_system_prompt ~system_prompt:""
             ~model ~store ~tools ~provider_model:"injected/provider"
             ~models_path:"models.json" ~on_text_delta:(fun _ -> ())
             ~on_tool_result:(fun _ -> ()) ~id ~prompt:"go" ~max_turns:5)
      in
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      let result =
        List.find (fun message -> message.Context.role = "toolResult") messages
      in
      match result.Context.details with
      | Some details ->
          assert (Boilerplate.Util.string_field "entryId" details = Some "e");
          assert (Boilerplate.Util.field "summary" details = None);
          (match Boilerplate.Util.string_field "replaySummary" details with
           | Some summary ->
               assert
                 (String.starts_with ~prefix:"shell \"printf hello\" (ok "
                    summary);
               assert (contains summary "s)" || contains summary "m)")
           | None -> failwith "timed replay summary was not persisted")
      | None -> failwith "tool result summary was not persisted")

let test_offloaded_skill_list_summary_uses_full_catalogue () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      for index = 0 to 79 do
        let name = Printf.sprintf "skill-%03d" index in
        let skill_directory = Filename.concat root name in
        Unix.mkdir skill_directory 0o755;
        write_text (Filename.concat skill_directory "SKILL.md")
          (Printf.sprintf
             "---\nname: %s\ndescription: %s\n---\nInstructions.\n" name
             (String.make 300 'x'))
      done;
      with_env "BOILERPLATE_SKILLS" (Some root) (fun () ->
          let id = "offloaded-skill-list" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let call =
            { Model.argument_error = None; Model.id = "call-skills"; name = "skill_list";
              arguments = `Assoc [] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None; tool_calls = [call];
                  usage = Model.empty_usage; finish_reason = None };
                { Model.text = "done"; thinking = None; tool_calls = [];
                  usage = Model.empty_usage; finish_reason = None } ]
          in
          let model =
            injected_model_capability ~responses ~completions:(ref 0)
              ~received_schemas:(ref []) ~received_messages:(ref [])
          in
          let tools =
            compact_tools_capability
              ~execute_detailed:Tools.execute_with_models_detailed_with_store
          in
          let _ =
            ok
              (Agent_loop.run_tools_with_system_prompt ~system_prompt:""
                 ~model ~store ~tools ~provider_model:"" ~models_path:""
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~id ~prompt:"go" ~max_turns:5)
          in
          let results = Filename.concat directory (id ^ ".results") in
          assert ((Unix.lstat results).Unix.st_kind = Unix.S_DIR);
          assert (Array.length (Sys.readdir results) = 1);
          let session = ok (store.read ~id) in
          let messages = ok (Context.messages session) in
          let result =
            List.find (fun message -> message.Context.role = "toolResult") messages
          in
          match result.Context.details with
          | Some details ->
              assert
                (Boilerplate.Util.string_field "replaySummary" details
                = Some "skill_list count=80 (ok)")
          | None -> failwith "skill list result details were not persisted"))

let test_run_tools_injected_capabilities_success () =
  with_temp_dir (fun directory ->
      let id = "tools-success" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let call_1 =
        { Model.argument_error = None; Model.id = "call-1"; name = "injected";
          arguments = `Assoc ["query", `String "one"] }
      in
      let call_2 =
        { Model.argument_error = None; Model.id = "call-2"; name = "injected";
          arguments = `Assoc ["query", `String "two"] }
      in
      let responses =
        ref
          [ { Model.text = "working"; thinking = None; tool_calls = [call_1; call_2];
              usage =
                { Model.prompt_tokens = Some 10; completion_tokens = Some 2;
                  total_tokens = Some 12; cached_prompt_tokens = Some 1;
                  cache_creation_tokens = Some 0; cost = None }; finish_reason = None };
            { Model.text = "final reply"; thinking = None; tool_calls = [];
              usage =
                { Model.prompt_tokens = Some 5; completion_tokens = Some 3;
                  total_tokens = Some 8; cached_prompt_tokens = Some 2;
                  cache_creation_tokens = Some 1; cost = None }; finish_reason = None } ]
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
            (fun ~store:_ ~provider_model ~models_path ~session_dir ~id ~call ->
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
         = [("call-1", "injected", Some details_1, None);
            ("call-2", "injected", Some details_2, None)]);
      assert (List.rev !deltas = ["working"; "final reply"]);
      assert (run.Agent_loop.reply = Some "final reply");
      assert (run.Agent_loop.error = None);
      assert (run.Agent_loop.model_calls = 2);
      assert (run.Agent_loop.usage.Model.prompt_tokens = Some 15);
      assert (run.Agent_loop.usage.Model.completion_tokens = Some 5);
      assert (run.Agent_loop.usage.Model.total_tokens = Some 20);
      assert (run.Agent_loop.usage.Model.cached_prompt_tokens = Some 3);
      assert (run.Agent_loop.usage.Model.cache_creation_tokens = Some 1);
      assert
        (run.Agent_loop.tool_results
         = [("call-1", "injected", Some details_1);
            ("call-2", "injected", Some details_2)]);
      let session = ok (store.read ~id) in
      let usage_entries =
        List.filter (fun entry -> entry.Session.kind = "usage") session.Session.entries
      in
      assert (List.length usage_entries = 1);
      (match Session.json (List.hd usage_entries) with
       | `Assoc fields ->
         assert (List.assoc_opt "modelCalls" fields = Some (`Int 2));
         assert
           (List.assoc_opt "usage" fields
            = Some (Model.usage_to_json run.Agent_loop.usage))
       | _ -> failwith "usage entry is not an object");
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

let test_run_tools_tool_error_allows_retry () =
  with_temp_dir (fun directory ->
      let id = "tools-error" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let tool_call =
        { Model.argument_error = None; Model.id = "call-1"; name = "shell";
          arguments = `Assoc ["command", `String "false"] }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [tool_call];
              usage =
                { Model.prompt_tokens = Some 4; completion_tokens = Some 1;
                  total_tokens = Some 5; cached_prompt_tokens = None;
                  cache_creation_tokens = None; cost = None }; finish_reason = None };
            { Model.text = "recovered"; thinking = None; tool_calls = [];
              usage =
                { Model.prompt_tokens = Some 6; completion_tokens = Some 2;
                  total_tokens = Some 8; cached_prompt_tokens = None;
                  cache_creation_tokens = None; cost = None }; finish_reason = None } ]
      in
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
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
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
      assert (!completions = 2);
      assert (!executions = 1);
      assert
        (List.rev !received_schemas = [[injected_tool_schema]; [injected_tool_schema]]);
      assert (run.Agent_loop.reply = Some "recovered");
      assert (run.Agent_loop.error = None);
      assert (run.Agent_loop.model_calls = 2);
      assert (run.Agent_loop.usage.Model.prompt_tokens = Some 10);
      assert (run.Agent_loop.usage.Model.completion_tokens = Some 3);
      assert (run.Agent_loop.usage.Model.total_tokens = Some 13);
      assert (run.Agent_loop.tool_results = [("call-1", "shell", None)]);
      (match List.rev !callbacks with
       | [("call-1", "shell", None, Some summary)] ->
           assert
             (String.starts_with ~prefix:"shell \"false\" (exit 125 "
                summary);
           assert (contains summary "s)" || contains summary "m)")
       | _ -> failwith "timed tool failure summary was not reported");
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert (roles messages = ["user"; "assistant"; "toolResult"; "assistant"]);
      let results = tool_messages messages in
      assert (List.length results = 1);
      let text = Yojson.Basic.to_string (List.hd results).Context.content in
      assert (contains text "injected tool failure");
      assert (contains text "[exit 125]"))

let test_run_tools_malformed_arguments_allow_sibling_and_retry () =
  with_temp_dir (fun directory ->
      let id = "tools-malformed-arguments" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let bad_call =
        { Model.argument_error = Some "Invalid token"; Model.id = "bad";
          name = "injected"; arguments = `Assoc ["mustNotExecute", `Bool true] }
      in
      let good_call =
        { Model.argument_error = None; Model.id = "good"; name = "injected";
          arguments = `Assoc ["value", `Int 1] }
      in
      let responses =
        ref
          [ { Model.text = "working"; thinking = None;
              tool_calls = [bad_call; good_call];
              usage = Model.empty_usage; finish_reason = None };
            { Model.text = "recovered"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let executed = ref [] in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call ->
              if call.Model.id = "bad" then
                failwith "malformed arguments reached tool execution";
              executed := call.Model.id :: !executed;
              Ok
                ({ Tool.stdout = "good output"; stderr = ""; exit_code = 0;
                   truncated = false },
                 None))
      in
      let run =
        ok
          (Agent_loop.run_tools ~model ~store ~tools
             ~provider_model:"injected/provider" ~models_path:"injected-models.json"
             ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
             ~id ~prompt:"go" ~max_turns:5)
      in
      assert (!completions = 2);
      assert (List.rev !executed = ["good"]);
      assert (run.Agent_loop.reply = Some "recovered");
      assert (run.Agent_loop.error = None);
      assert (run.Agent_loop.model_calls = 2);
      assert
        (run.Agent_loop.tool_results
         = [("bad", "injected", None); ("good", "injected", None)]);
      assert
        (List.rev !received_messages
         |> List.map roles
         = [["user"]; ["user"; "assistant"; "toolResult"; "toolResult"]]);
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert
        (roles messages
         = ["user"; "assistant"; "toolResult"; "toolResult"; "assistant"]);
      let assistant = List.nth messages 1 in
      assert (contains (Yojson.Basic.to_string assistant.Context.content) "working");
      (match assistant.Context.tool_calls with
       | [bad; _] -> assert (Boilerplate.Util.field "arguments" bad = Some (`Assoc []))
       | _ -> failwith "assistant tool calls were not preserved");
      let results = tool_messages messages in
      assert (List.length results = 2);
      let bad_text =
        Yojson.Basic.to_string (List.hd results).Context.content
      in
      let good_text =
        Yojson.Basic.to_string (List.nth results 1).Context.content
      in
      assert (contains bad_text "invalid tool call arguments: Invalid token");
      assert (contains bad_text "[exit 125]");
      assert (contains good_text "good output"))

let test_run_tools_reports_usage_append_failure () =
  with_temp_dir (fun directory ->
      let id = "tools-usage-append-error" in
      let base = Store.jsonl ~session_dir:directory in
      let _ = ok (base.create ~id ~cwd:"/tmp/work") in
      let store =
        { base with
          Store.append_usage_unlocked =
            (fun ~id:_ ~model_calls:_ ~usage:_ ->
              Error "injected usage append failure") }
      in
      let responses =
        ref
          [ { Model.text = "done"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Error "unexpected tool execution")
      in
      let run =
        ok
          (Agent_loop.run_tools ~model ~store ~tools
             ~provider_model:"injected/provider" ~models_path:"injected-models.json"
             ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
             ~id ~prompt:"go" ~max_turns:5)
      in
      assert (run.Agent_loop.model_calls = 1);
      assert (run.Agent_loop.reply = None);
      assert
        (run.Agent_loop.error
         = Some "failed to append usage record: injected usage append failure"))

let test_run_chat_metadata_usage_append_failure () =
  with_temp_dir (fun directory ->
      let id = "chat-usage-append-error" in
      let base = Store.jsonl ~session_dir:directory in
      let _ = ok (base.create ~id ~cwd:"/tmp/work") in
      let store =
        { base with
          Store.append_usage_with_metadata_unlocked =
            (fun ~id:_ ~model_calls:_ ~usage:_ ~metadata:_ ->
              Error "injected chat usage append failure") }
      in
      let responses =
        ref
          [ { Model.text = "done"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let metadata : Boilerplate.Model_profile.metadata =
        { provider = "injected"; model_id = "model";
          profile = None; thinking = "off" }
      in
      match
        Agent_loop.run_chat_with_system_prompt_and_metadata ~system_prompt:""
          ~metadata ~model ~store ~id ~prompt:"go"
      with
      | Ok reply -> failwith ("usage failure surfaced reply: " ^ reply)
      | Error error ->
        assert (error = "injected chat usage append failure");
        let session = ok (store.read ~id) in
        let messages = ok (Context.messages session) in
        assert (List.length messages = 2);
        assert
          (contains
             (Yojson.Basic.to_string (List.nth messages 1).Context.content)
             "done"))

let test_run_tools_max_turns_guard () =
  with_temp_dir (fun directory ->
      let id = "tools-max-turns" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let response id =
        { Model.text = ""; thinking = None;
          usage =
            { Model.prompt_tokens = Some 1; completion_tokens = None;
              total_tokens = None; cached_prompt_tokens = None;
              cache_creation_tokens = None; cost = None };
          tool_calls =
            [{ Model.argument_error = None; Model.id = id; name = "injected"; arguments = `Assoc [] }]; finish_reason = None }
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
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call ->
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
      assert (run.Agent_loop.model_calls = 3);
      assert (run.Agent_loop.usage.Model.prompt_tokens = Some 3);
      let session = ok (store.read ~id) in
      assert
        (List.exists (fun entry -> entry.Session.kind = "usage") session.Session.entries);
      assert
        (List.map (fun (id, _, _) -> id) run.Agent_loop.tool_results
         = ["call-1"; "call-2"]);
      assert (List.length run.Agent_loop.tool_results = 2);
      assert
        (List.map (fun (id, _, _, _) -> id) (List.rev !callbacks)
         = ["call-1"; "call-2"]);
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      assert
        (roles messages
         = ["user"; "assistant"; "toolResult"; "assistant"; "toolResult"]))

let test_tool_result_summary_arguments () =
  let output ?(stdout = "") ?(exit_code = 0) ?(truncated = false) () =
    { Tool.stdout = stdout; stderr = ""; exit_code; truncated }
  in
  let call name fields =
    { Model.argument_error = None; Model.id = "call"; name; arguments = `Assoc fields }
  in
  let check name fields output expected =
    assert (Agent_loop.tool_result_summary (call name fields) output = Some expected)
  in
  check "shell" ["command", `String "printf hello"] (output ())
    "shell \"printf hello\" (ok)";
  check "view_image" ["path", `String "pixel.png"] (output ())
    "view_image \"pixel.png\" (ok)";
  check "read_file" ["path", `String "note.txt"] (output ~stdout:"hello" ())
    "read_file \"note.txt\" bytes=5 (ok)";
  check "read_file" ["path", `String "note.txt"]
    (output ~stdout:"hello\n[output truncated]" ~truncated:true ())
    "read_file \"note.txt\" bytes=24 truncated=true (ok)";
  check "write_file"
    ["path", `String "note.txt"; "content", `String "hello world"] (output ())
    "write_file \"note.txt\" bytes=11 (ok)";
  check "write_file"
    ["path", `String "note.txt"; "content", `String "hello"]
    (output ~stdout:"wrote note.txt: +1/0\n" ())
    "write_file \"note.txt\" bytes=5 +1/-0 (ok)";
  check "write_file"
    ["path", `String "note.txt"; "content", `String "hello\nworld"]
    (output ~stdout:"wrote note.txt: +2/1\n" ())
    "write_file \"note.txt\" bytes=11 +2/-1 (ok)";
  check "search_files"
    ["pattern", `String "hello"; "path", `String "."] (output ())
    "search_files pattern=\"hello\" path=\".\" (ok)";
  check "web_search" ["query", `String "OCaml JSONL"] (output ())
    "web_search \"OCaml JSONL\" (ok)";
  check "fetch_content" ["url", `String "https://example.com"] (output ())
    "fetch_content \"https://example.com\" (ok)";
  check "fetch_content" ["responseId", `String "response-1"] (output ())
    "fetch_content \"response-1\" (ok)";
  check "subagent"
    ["tasks", `List [`String "one"; `String "two"]] (output ())
    "subagent tasks=2 task=\"one\" depth=0 max_depth=1 (ok)";
  check "subagent" ["tasks", `List []] (output ())
    "subagent tasks=0 depth=0 max_depth=1 (ok)";
  check "subagent"
    ["tasks", `List [`String "one"]; "timeout_seconds", `Int 5] (output ())
    "subagent tasks=1 task=\"one\" timeout=5s depth=0 max_depth=1 (ok)";
  check "subagent"
    ["tasks", `List [`String "one"]; "timeout_seconds", `Int 0] (output ())
    "subagent tasks=1 task=\"one\" timeout=invalid depth=0 max_depth=1 (ok)";
  check "subagent"
    ["tasks", `List [`String "one"];
     "tools", `List [`String "skill_list"; `String "read_file"];
     "profile", `String "routine"; "thinking", `String "high"]
    (output ())
    "subagent tasks=1 task=\"one\" tools=skill_list,read_file depth=0 max_depth=1 profile=routine thinking=high (ok)";
  check "subagent"
    ["tasks", `List [`String "one"]; "profile", `String "BAD!!";
     "thinking", `String "HIGH"]
    (output ())
    "subagent tasks=1 task=\"one\" depth=0 max_depth=1 profile=invalid thinking=invalid (ok)";
  check "subagent"
    ["action", `String "run"; "tasks", `List [`String "one"]] (output ())
    "subagent tasks=1 task=\"one\" action=\"run\" depth=0 max_depth=1 (ok)";
  check "subagent"
    ["action", `String "steer"; "id", `String "child";
     "message", `String "continue the investigation"] (output ())
    "subagent action=\"steer\" id=\"child\" message=\"continue the investigation\" (ok)";
  check "subagent"
    ["action", `String "start"; "tasks", `List [`String "one"];
     "tools", `List [`String "read_file"]; "timeout_seconds", `Int 5;
     "profile", `String "routine"; "thinking", `String "high"] (output ())
    "subagent action=\"start\" tasks=1 task=\"one\" tools=read_file timeout=5s depth=0 max_depth=1 profile=routine thinking=high (ok)";
  check "subagent"
    ["action", `String "resume"; "id", `String "child";
     "tasks", `List [`String "one"]; "tools", `List [`String "read_file"];
     "timeout_seconds", `Int 5] (output ())
    "subagent action=\"resume\" id=\"child\" tasks=1 task=\"one\" tools=read_file timeout=5s depth=0 max_depth=1 (ok)";
  check "process"
    ["action", `String "status"; "id", `String "job"]
    (output ~stdout:"{\"status\":\"running\"}" ())
    "process action=\"status\" id=\"job\" status=running (ok)";
  check "process"
    ["action", `String "output"; "id", `String "job"]
    (output ~stdout:"{\"status\":\"running\",\"stdout_bytes\":5}" ())
    "process action=\"output\" id=\"job\" status=running stdout_bytes=5 (ok)";
  check "process"
    ["action", `String "stop"; "id", `String "job"]
    (output ~stdout:"not json" ())
    "process action=\"stop\" id=\"job\" (ok)";
  check "state" [] (output ()) "state (ok)";
  check "skill_list" []
    (output ~stdout:"## Skills\n- one: First\n- two: Second\nDiagnostics:\nbad: invalid\n" ())
    "skill_list count=2 (ok)";
  check "skill_read" ["name", `String "demo"] (output ())
    "skill_read \"demo:SKILL.md\" (ok)";
  check "skill_read"
    ["name", `String "demo"; "path", `String "references/ref.txt"] (output ())
    "skill_read \"demo:references/ref.txt\" (ok)";
  assert
    (Agent_loop.tool_result_summary
       (call "skill_read" ["name", `String "demo"; "path", `Int 1]) (output ())
     = None);
  check "memory_read" ["target", `String "daily"] (output ())
    "memory_read \"daily\" (ok)";
  check "memory_read" ["target", `String "daily"; "date", `String "2026-12-22"] (output ())
    "memory_read target=\"daily\" date=\"2026-12-22\" (ok)";
  check "memory_write"
    ["target", `String "note"; "path", `String "x"; "content", `String "hello"] (output ())
    "memory_write target=\"note\" path=\"x\" mode=\"append\" bytes=5 (ok)";
  check "memory_edit"
    ["target", `String "note"; "path", `String "x"; "oldText", `String "old";
     "newText", `String "new"; "replaceAll", `Bool true] (output ())
    "memory_edit target=\"note\" path=\"x\" replaceAll=true (ok)";
  check "memory_forget"
    ["target", `String "daily"; "date", `String "2026-12-22";
     "oldText", `String "old"] (output ())
    "memory_forget target=\"daily\" date=\"2026-12-22\" (ok)";
  check "memory_delete"
    ["target", `String "long_term"; "confirm", `Bool true] (output ())
    "memory_delete target=\"long_term\" confirm=true (ok)";
  check "memory_search" ["query", `String "match"] (output ~stdout:"MEMORY.md:1: match\n" ())
    "memory_search query=\"match\" limit=5 results=1 (ok)";
  let scratchpad_list =
    "- [ ] <!-- scratchpad:a --> alpha\n- [x] <!-- scratchpad:b --> beta\n"
  in
  check "scratchpad" ["action", `String "list"]
    (output ~stdout:scratchpad_list ())
    "scratchpad action=\"list\" count=2 (ok)";
  check "scratchpad"
    ["action", `String "add"; "id", `String "a"]
    (output ~stdout:"added a\n" ())
    "scratchpad action=\"add\" id=\"a\" count=1 (ok)";
  check "scratchpad" ["action", `String "add"]
    (output ~stdout:"added item-abc\n" ())
    "scratchpad action=\"add\" id=\"item-abc\" count=1 (ok)";
  check "scratchpad"
    ["action", `String "update"; "id", `String "a"]
    (output ~stdout:"updated a\n" ())
    "scratchpad action=\"update\" id=\"a\" count=1 (ok)";
  check "scratchpad"
    ["action", `String "remove"; "id", `String "a"]
    (output ~stdout:"removed a\n" ())
    "scratchpad action=\"remove\" id=\"a\" count=1 (ok)";
  check "scratchpad"
    ["action", `String "remove"; "ids", `List [`String "a"; `String "b"]]
    (output ~stdout:"removed 2 item(s)\n" ())
    "scratchpad action=\"remove\" id=\"a\" ids=2 count=2 (ok)";
  let long_id = String.make 80 'i' in
  assert
    (Agent_loop.tool_result_summary
       (call "scratchpad"
          ["action", `String "update"; "id", `String long_id])
       (output ())
     = Some
         ("scratchpad action=\"update\" id=\""
          ^ String.make 60 'i' ^ "...\" count=1 (ok)"));
  assert
    (Agent_loop.tool_result_summary
       (call "scratchpad" ["action", `String "done"]) (output ())
     = None);
  check "session_list" [] (output ~stdout:"id=a path=a.jsonl entries=1\n" ())
    "session_list sessions=1 (ok)";
  check "session_search" ["query", `String "needle"]
    (output ~stdout:"session:a:2: needle\n" ())
    "session_search query=\"needle\" limit=5 results=1 (ok)";
  check "session_read" ["id", `String "a"; "offset", `Int 1; "limit", `Int 20] (output ())
    "session_read id=\"a\" offset=1 limit=20 bytes=0 (ok)";
  check "compact_context" [] (output ())
    "compact_context keep_user_turns=1 (ok)";
  check "compact_context" ["keep_user_turns", `Int 0] (output ())
    "compact_context keep_user_turns=0 (ok)";
  check "compact_context" ["keep_user_turns", `Int (-1)] (output ~exit_code:1 ())
    "compact_context keep_user_turns=invalid (exit 1)";
  assert
    (Agent_loop.tool_result_summary
       (call "subagent" ["tasks", `List [`Int 1]]) (output ())
     = None);
  check "web_search"
    ["queries", `List [`String "first"; `String "second"]] (output ())
    "web_search query=\"first\" queries=2 (ok)";
  check "fetch_content"
    ["urls", `List [`String "https://one.example"; `String "https://two.example"]]
    (output ())
    "fetch_content url=\"https://one.example\" urls=2 (ok)";
  check "web_search" ["queries", `List []] (output ())
    "web_search queries=0 (ok)";
  check "edit_file"
    ["path", `String "note.txt"; "oldText", `String "old\nline";
     "newText", `String "new\nline"]
    (output ~stdout:"edited note.txt: replaced 2 occurrence(s); first at line 1\n" ())
    "edit_file \"note.txt\" +4/-4 (ok)";
  check "edit_file"
    ["path", `String "note.txt"; "oldText", `String "old";
     "newText", `String "new"; "replaceAll", `Bool true]
    (output ~stdout:"edited note.txt: replaced 3 occurrence(s); first at line 1\n" ())
    "edit_file \"note.txt\" replaceAll=true +3/-3 (ok)";
  check "edit_file"
    ["path", `String "note.txt"; "oldText", `String "old";
     "newText", `String "new"; "lint", `String "false"]
    (output ~stdout:"edited note.txt: replaced 1 occurrence(s); first at line 1\n"
       ~exit_code:4 ())
    "edit_file \"note.txt\" lint=\"false\" +1/-1 (exit 4)";
  check "edit_file"
    ["path", `String "note.txt"; "oldText", `String "old\nline";
     "newText", `String ""]
    (output ~stdout:"edited note.txt: replaced 2 occurrence(s); first at line 1\n" ())
    "edit_file \"note.txt\" +0/-4 (ok)";
  check "edit_file" ["path", `String "note.txt"] (output ())
    "edit_file \"note.txt\" (ok)";
  check "edit_file" ["path", `String "note.txt"]
    (output ~stdout:"edited note.txt: replaced 2 occurrence(s); first at line 1\n" ())
    "edit_file \"note.txt\" (ok)";
  check "edit_file"
    ["path", `String "note.txt"; "oldText", `Int 1; "newText", `String "new"]
    (output ~stdout:"edited note.txt: replaced 1 occurrence(s); first at line 1\n" ())
    "edit_file \"note.txt\" (ok)";
  check "edit_file" ["path", `String "x="] (output ())
    "edit_file \"x=\" (ok)";
  assert
    (Agent_loop.tool_result_summary
       (call "edit_file" ["oldText", `String "old"]) (output ())
     = None);
  assert
    (Agent_loop.tool_result_summary
       (call "edit_file" ["path", `Int 1]) (output ())
     = None)

let test_tool_result_summary_status_and_safety () =
  let output ?(stdout = "") ?(exit_code = 0) () =
    { Tool.stdout = stdout; stderr = ""; exit_code; truncated = false }
  in
  let call name fields =
    { Model.argument_error = None; Model.id = "call"; name; arguments = `Assoc fields }
  in
  assert
    (Agent_loop.tool_result_summary
       (call "shell" ["command", `String "printf hello"])
       (output ~exit_code:125 ())
     = Some "shell \"printf hello\" (exit 125)");
  let long = String.make 80 'x' in
  assert
    (Agent_loop.tool_result_summary
       (call "shell" ["command", `String long]) (output ())
     = Some
         ("shell \"" ^ String.make 60 'x' ^ "...\" (ok)"));
  assert
    (Agent_loop.tool_result_summary
       (call "shell"
          ["command", `String "printf hello\nworld\t\001"])
       (output ())
     = Some "shell \"printf hello\\nworld\\t\\x01\" (ok)");
  assert
    (Agent_loop.tool_result_summary
       (call "shell" ["command", `Int 1]) (output ())
     = None);
  assert
    (Agent_loop.tool_result_summary
       (call "unknown" []) (output ())
     = None);
  assert
    (Agent_loop.tool_result_summary
       (call "web_search" ["queries", `String "not json"]) (output ())
     = None);
  assert
    (Agent_loop.tool_result_summary
       (call "fetch_content" ["urls", `Int 1]) (output ())
     = None);
  assert
    (Agent_loop.tool_result_summary
       (call "write_file" ["path", `String "note.txt"]) (output ())
     = None);
  (match
    Agent_loop.tool_result_summary
      (call "write_file"
         ["path", `String "note.txt"; "content", `String "secret-content\nline"])
      (output ~stdout:"wrote note.txt: +2/0\n" ())
  with
  | Some summary ->
    assert (summary = "write_file \"note.txt\" bytes=19 +2/-0 (ok)");
    assert (not (contains summary "secret-content"))
  | None -> failwith "write_file summary is missing");
  (match
    Agent_loop.tool_result_summary
      (call "edit_file"
         ["path", `String "note.txt"; "oldText", `String "secret-old\nline";
          "newText", `String "secret-new\nline"; "lint", `String "false"])
      (output
         ~stdout:"edited note.txt: replaced 2 occurrence(s); first at line 1\nlint: secret-lint-output\n"
         ())
  with
  | Some summary ->
    assert
      (summary = "edit_file \"note.txt\" lint=\"false\" +4/-4 (ok)");
    assert (not (contains summary "secret-old"));
    assert (not (contains summary "secret-new"));
    assert (not (contains summary "secret-lint-output"))
  | None -> failwith "edit_file summary is missing");
  match
    Agent_loop.tool_result_summary
      (call "memory_edit"
         ["target", `String "note"; "path", `String "x";
          "oldText", `String "secret-old"; "newText", `String "secret-new"])
      (output ())
  with
  | Some summary ->
    assert (summary = "memory_edit target=\"note\" path=\"x\" (ok)");
    assert (not (contains summary "secret-old"));
    assert (not (contains summary "secret-new"))
  | None -> failwith "memory_edit summary is missing"

let test_tool_result_summary_elapsed_format () =
  let output = { Tool.stdout = ""; stderr = ""; exit_code = 0; truncated = false } in
  let call =
    { Model.argument_error = None; Model.id = "call"; name = "shell";
      arguments = `Assoc ["command", `String "printf hello"] }
  in
  let summary seconds =
    Agent_loop.tool_result_summary ~elapsed_seconds:seconds call output
  in
  assert (summary 0.5 = Some "shell \"printf hello\" (ok 1s)");
  assert (summary 59.5 = Some "shell \"printf hello\" (ok 60s)");
  assert (summary 60.0 = Some "shell \"printf hello\" (ok 1m0s)");
  assert (summary 143.0 = Some "shell \"printf hello\" (ok 2m23s)");
  assert (summary 3600.0 = Some "shell \"printf hello\" (ok 1h0m0s)");
  assert (summary 3723.0 = Some "shell \"printf hello\" (ok 1h2m3s)");
  let failed =
    { output with Tool.exit_code = 1 }
  in
  assert
    (Agent_loop.tool_result_summary ~elapsed_seconds:90.0 call failed
     = Some "shell \"printf hello\" (exit 1 1m30s)")

let test_tool_result_summary_excludes_elapsed_for_non_timeout_tools () =
  let output = { Tool.stdout = ""; stderr = ""; exit_code = 0; truncated = false } in
  let call =
    { Model.argument_error = None; Model.id = "call"; name = "edit_file";
      arguments = `Assoc ["path", `String "note.txt"] }
  in
  assert
    (Agent_loop.tool_result_summary ~elapsed_seconds:90.0 call output
     = Some "edit_file \"note.txt\" (ok)")

let test_tool_call_summary () =
  let call name fields =
    { Model.argument_error = None; Model.id = "call"; name; arguments = `Assoc fields }
  in
  (match
     Agent_loop.tool_call_summary
       (call "subagent"
          ["tasks", `List [`String "one"; `String "two"]])
   with
   | Some summary ->
     assert (String.starts_with ~prefix:"subagent tasks=2" summary);
     assert (not (contains summary "(ok)"))
   | None -> failwith "subagent start summary is missing");
  assert
    (Agent_loop.tool_call_summary
       (call "shell"
          ["command", `String "printf hello\nworld\t\001"])
     = Some "shell \"printf hello\\nworld\\t\\x01\"");
  assert
    (Agent_loop.tool_call_summary
       (call "shell" ["command", `String "printf hello"])
     = Some "shell \"printf hello\"");
  assert
    (Agent_loop.tool_call_summary
       (call "read_file" ["path", `String "note.txt"])
     = Some "read_file \"note.txt\"");
  assert
    (Agent_loop.tool_call_summary
       (call "process"
          ["action", `String "status"; "id", `String "job"])
     = Some "process action=\"status\" id=\"job\"");
  assert
    (Agent_loop.tool_call_summary (call "state" []) = Some "state")

let test_tool_call_start_callback () =
  with_temp_dir (fun directory ->
      let id = "tool-call-start" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let call =
        { Model.argument_error = None; Model.id = "call-start"; name = "shell";
          arguments = `Assoc ["command", `String "printf hello"] }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [call];
              usage = Model.empty_usage; finish_reason = None };
            { Model.text = "done"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let events = ref [] in
      let callbacks = ref [] in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              events := "execute" :: !events;
              Ok
                ({ Tool.stdout = "ok"; stderr = ""; exit_code = 0;
                   truncated = false },
                 None))
      in
      let _ =
        ok
          (Agent_loop.run_tools_with_thinking_and_compaction_callbacks_content_and_queue_drain
             ~drain_queues:(fun ~include_follow_up:_ ~final_turn:_ ~append:_ () ->
               Ok false)
             ~on_thinking_delta:(fun _ -> ()) ~on_context_compacted:(fun _ -> ())
             ~system_prompt:"" ~metadata:None ~model ~store ~tools
             ~provider_model:"injected/model" ~models_path:"models.json"
             ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
             ~on_tool_call:(fun (call_id, tool_name, summary, started_at) ->
               events := "callback" :: !events;
               callbacks := (call_id, tool_name, summary, started_at) :: !callbacks)
             ~id ~prompt_content:(`String "go") ~max_turns:3)
      in
      (match List.rev !callbacks with
      | [("call-start", "shell", "shell \"printf hello\"", Some started_at)] ->
          assert (started_at > 0.0)
      | callbacks -> failwith ("unexpected tool-call callbacks: " ^ string_of_int (List.length callbacks)));
      assert (List.rev !events = ["callback"; "execute"]))

let test_run_chat_system_prompt_replaces_persisted_system () =
  with_temp_dir (fun directory ->
      let id = "chat-persisted-system" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let _ = ok (store.append_message ~id ~role:"system" ~text:"persisted system") in
      let _ = ok (store.append_message ~id ~role:"user" ~text:"before") in
      let received = ref [] in
      let model : Model.capability =
        { Model.config = injected_model_config;
          complete =
            (fun ~messages ->
              received := messages;
              Ok "chat reply");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed");
          complete_detailed =
            (fun ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed") }
      in
      let _ =
        ok
          (Agent_loop.run_chat_with_system_prompt ~system_prompt:"ephemeral chat system"
             ~model ~store ~id ~prompt:"hello")
      in
      let system_messages =
        List.filter (fun message -> message.Context.role = "system") !received
      in
      assert (List.length system_messages = 1);
      assert ((List.hd system_messages).Context.content
              = `String "ephemeral chat system");
      let session = ok (store.read ~id) in
      let durable = ok (Context.messages session) in
      assert (List.exists (fun message -> message.Context.role = "system") durable);
      assert
        (not
           (contains (read_file (Store.session_path directory id))
              "ephemeral chat system")))

let test_run_tools_system_prompt_metadata_replaces_persisted_system () =
  with_temp_dir (fun directory ->
      let id = "tools-persisted-system" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let _ = ok (store.append_message ~id ~role:"system" ~text:"persisted system") in
      let call =
        { Model.argument_error = None; Model.id = "call-system"; name = "injected"; arguments = `Assoc [] }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [call];
              usage = Model.empty_usage; finish_reason = None };
            { Model.text = "done"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Ok
                ({ Tool.stdout = "output"; stderr = ""; exit_code = 0;
                   truncated = false },
                 None))
      in
      let metadata : Boilerplate.Model_profile.metadata =
        { provider = "injected"; model_id = "model";
          profile = Some "routine"; thinking = "high" }
      in
      let run =
        ok
          (Agent_loop.run_tools_with_system_prompt_and_metadata
             ~system_prompt:"ephemeral tools system" ~metadata:(Some metadata)
             ~model ~store ~tools ~provider_model:"injected/provider"
             ~models_path:"models.json" ~on_text_delta:(fun _ -> ())
             ~on_tool_result:(fun _ -> ()) ~id ~prompt:"go" ~max_turns:5)
      in
      assert (run.Agent_loop.reply = Some "done");
      let turns = List.rev !received_messages in
      assert (List.length turns = 2);
      List.iter
        (fun messages ->
          let system_messages =
            List.filter (fun message -> message.Context.role = "system") messages
          in
          assert (List.length system_messages = 1);
          assert ((List.hd system_messages).Context.content
                  = `String "ephemeral tools system"))
        turns;
      let session = ok (store.read ~id) in
      let usage =
        List.find (fun entry -> entry.Session.kind = "usage") session.Session.entries
      in
      let json = Boilerplate.Util.field "model" (Session.json usage) in
      match json with
      | None -> failwith "combined tool usage has no model metadata"
      | Some json -> (
        match Boilerplate.Model_profile.metadata_of_json json with
        | None -> failwith "combined tool usage metadata is malformed"
        | Some actual ->
          assert (actual.provider = metadata.provider);
          assert (actual.model_id = metadata.model_id);
          assert (actual.profile = metadata.profile);
          assert (actual.thinking = metadata.thinking)))

let test_run_chat_empty_prompt_filters_persisted_system () =
  with_temp_dir (fun directory ->
      let id = "chat-empty-persisted-system" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let _ = ok (store.append_message ~id ~role:"system" ~text:"persisted system") in
      let received = ref [] in
      let model : Model.capability =
        { Model.config = injected_model_config;
          complete =
            (fun ~messages ->
              received := messages;
              Ok "chat reply");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed");
          complete_detailed =
            (fun ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected complete_detailed") }
      in
      let _ =
        ok
          (Agent_loop.run_chat_with_system_prompt ~system_prompt:""
             ~model ~store ~id ~prompt:"hello")
      in
      assert (List.for_all (fun message -> message.Context.role <> "system") !received);
      let session = ok (store.read ~id) in
      let durable = ok (Context.messages session) in
      assert (List.exists (fun message -> message.Context.role = "system") durable))

let test_run_tools_empty_prompt_filters_persisted_system () =
  with_temp_dir (fun directory ->
      let run_case id metadata =
        let store = Store.jsonl ~session_dir:directory in
        let _ = ok (store.create ~id ~cwd:"/tmp/work") in
        let _ = ok (store.append_message ~id ~role:"system" ~text:"persisted system") in
        let call =
          { Model.argument_error = None; Model.id = "call-empty"; name = "injected"; arguments = `Assoc [] }
        in
        let responses =
          ref
            [ { Model.text = ""; thinking = None; tool_calls = [call];
                usage = Model.empty_usage; finish_reason = None };
              { Model.text = "done"; thinking = None; tool_calls = [];
                usage = Model.empty_usage; finish_reason = None } ]
        in
        let completions = ref 0 in
        let received_schemas = ref [] in
        let received_messages = ref [] in
        let model =
          injected_model_capability ~responses ~completions ~received_schemas
            ~received_messages
        in
        let tools =
          injected_tools_capability
            ~execute_detailed:
              (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                Ok
                  ({ Tool.stdout = "output"; stderr = ""; exit_code = 0;
                     truncated = false },
                   None))
        in
        let run =
          match metadata with
          | None ->
            ok
              (Agent_loop.run_tools_with_system_prompt ~system_prompt:""
                 ~model ~store ~tools ~provider_model:"injected/provider"
                 ~models_path:"models.json" ~on_text_delta:(fun _ -> ())
                 ~on_tool_result:(fun _ -> ()) ~id ~prompt:"go" ~max_turns:5)
          | Some _ ->
            ok
              (Agent_loop.run_tools_with_system_prompt_and_metadata ~system_prompt:""
                 ~metadata ~model ~store ~tools ~provider_model:"injected/provider"
                 ~models_path:"models.json" ~on_text_delta:(fun _ -> ())
                 ~on_tool_result:(fun _ -> ()) ~id ~prompt:"go" ~max_turns:5)
        in
        assert (run.Agent_loop.reply = Some "done");
        let turns = List.rev !received_messages in
        assert (List.length turns = 2);
        List.iter
          (fun messages ->
            assert (List.for_all (fun message -> message.Context.role <> "system") messages))
          turns;
        let session = ok (store.read ~id) in
        let durable = ok (Context.messages session) in
        assert (List.exists (fun message -> message.Context.role = "system") durable);
        let usage =
          List.find (fun entry -> entry.Session.kind = "usage") session.Session.entries
        in
        let model_json = Boilerplate.Util.field "model" (Session.json usage) in
        match metadata, model_json with
        | None, None -> ()
        | None, Some _ -> failwith "capability tools usage unexpectedly has model metadata"
        | Some _, None -> failwith "metadata tools usage has no model metadata"
        | Some expected, Some json -> (
          match Boilerplate.Model_profile.metadata_of_json json with
          | None -> failwith "metadata tools usage metadata is malformed"
          | Some actual ->
            assert (actual.provider = expected.provider);
            assert (actual.model_id = expected.model_id);
            assert (actual.profile = expected.profile);
            assert (actual.thinking = expected.thinking))
      in
      let metadata : Boilerplate.Model_profile.metadata =
        { provider = "injected"; model_id = "model";
          profile = Some "routine"; thinking = "high" }
      in
      run_case "empty-tools" None;
      run_case "empty-tools-metadata" (Some metadata))

let test_auto_compact_chat_at_threshold () =
  let session, received =
    chat_compaction_case ~context_window:(Some 100) ~auto_compact:"true"
  in
  assert
    (List.exists (fun entry -> entry.Session.kind = "compaction")
       session.Session.entries);
  assert
    (List.exists
       (fun message ->
         contains (Yojson.Basic.to_string message.Context.content) "compacted into")
       received)

let test_auto_compact_chat_below_threshold () =
  let session, _ =
    chat_compaction_case ~context_window:(Some 100_000) ~auto_compact:"true"
  in
  assert
    (not
       (List.exists (fun entry -> entry.Session.kind = "compaction")
          session.Session.entries))

let test_auto_compact_default_max_tokens_zero_uses_percent () =
  let session, _ =
    chat_compaction_case_with_max_tokens ~context_window:(Some 1_000_000)
      ~max_tokens:None
  in
  assert
    (not
       (List.exists (fun entry -> entry.Session.kind = "compaction")
          session.Session.entries))

let test_auto_compact_positive_max_tokens_caps_threshold () =
  let session, _ =
    chat_compaction_case_with_max_tokens ~context_window:(Some 1_000_000)
      ~max_tokens:(Some "256000")
  in
  assert
    (List.exists (fun entry -> entry.Session.kind = "compaction")
       session.Session.entries)

let test_auto_compact_max_tokens_zero_disables_cap () =
  let session, _ =
    chat_compaction_case_with_max_tokens ~context_window:(Some 1_000_000)
      ~max_tokens:(Some "0")
  in
  assert
    (not
       (List.exists (fun entry -> entry.Session.kind = "compaction")
          session.Session.entries))

let test_auto_compact_max_tokens_invalid () =
  with_temp_dir (fun directory ->
      with_env "BOILERPLATE_AUTO_COMPACT" (Some "true") (fun () ->
        with_env "BOILERPLATE_AUTO_COMPACT_MAX_TOKENS" (Some "-1") (fun () ->
            let id = "auto-max-tokens-invalid" in
            let store = Store.jsonl ~session_dir:directory in
            let _ = ok (store.create ~id ~cwd:"/tmp/work") in
            let received = ref [] in
            let config =
              { injected_model_config with Model.context_window = Some 100 }
            in
            let model = chat_capability config received in
            match Agent_loop.run_chat ~model ~store ~id ~prompt:"hello" with
            | Error error -> assert (contains error "non-negative integer")
            | Ok _ -> failwith "invalid auto_compact_max_tokens was accepted")))

let test_auto_compact_chat_disabled () =
  let session, _ =
    chat_compaction_case ~context_window:(Some 100) ~auto_compact:"false"
  in
  assert
    (not
       (List.exists (fun entry -> entry.Session.kind = "compaction")
          session.Session.entries))

let test_auto_compact_chat_without_context_window () =
  let session, _ =
    chat_compaction_case ~context_window:None ~auto_compact:"true"
  in
  assert
    (not
       (List.exists (fun entry -> entry.Session.kind = "compaction")
          session.Session.entries))

let test_auto_compact_chat_includes_system_prompt () =
  let without_system, _ =
    chat_compaction_case ~context_window:(Some 2_000) ~auto_compact:"true"
  in
  assert
    (not
       (List.exists (fun entry -> entry.Session.kind = "compaction")
          without_system.Session.entries));
  let with_system, _ =
    chat_compaction_case_with_options
      ~system_prompt:(String.make 10_000 's') ~keep:"1"
      ~context_window:(Some 2_000) ~auto_compact:"true"
  in
  assert
    (List.exists (fun entry -> entry.Session.kind = "compaction")
       with_system.Session.entries)

let test_auto_compact_chat_keep_zero () =
  let session, received =
    chat_compaction_case_with_options ~system_prompt:"" ~keep:"0"
      ~context_window:(Some 100) ~auto_compact:"true"
  in
  assert
    (List.exists (fun entry -> entry.Session.kind = "compaction")
       session.Session.entries);
  assert (List.length received = 2);
  assert (roles received = ["user"; "user"]);
  assert
    (contains (Yojson.Basic.to_string (List.hd received).Context.content)
       "compacted into");
  assert
    (contains
       (Yojson.Basic.to_string (List.nth received 1).Context.content) "current")

let test_auto_compact_env_validation () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "0" "1" (fun () ->
          let id = "auto-invalid-env" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let received = ref [] in
          let config =
            { injected_model_config with Model.context_window = Some 100 }
          in
          let model = chat_capability config received in
          match Agent_loop.run_chat ~model ~store ~id ~prompt:"hello" with
          | Error error -> assert (contains error "between 1 and 99")
          | Ok _ -> failwith "invalid auto-compaction percent was accepted"))

let test_auto_compact_uses_provider_prompt_tokens () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "50" "1" (fun () ->
          let id = "auto-provider-usage" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          List.iter
            (fun (role, text) ->
              let _ = ok (store.append_message ~id ~role ~text) in
              ())
            ["user", "one"; "assistant", "two"; "user", "three";
             "assistant", "four"];
          let call =
            { Model.argument_error = None; Model.id = "provider-call"; name = "injected"; arguments = `Assoc [] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None; tool_calls = [call];
                  usage = { Model.empty_usage with Model.prompt_tokens = Some 600 }; finish_reason = None };
                { Model.text = "done"; thinking = None; tool_calls = []; usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let config =
            { injected_model_config with Model.context_window = Some 1_000 }
          in
          let model =
            { (injected_model_capability ~responses ~completions
                 ~received_schemas ~received_messages) with
              Model.config = config }
          in
          let tools =
            injected_tools_capability
              ~execute_detailed:
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                  Ok
                    ({ Tool.stdout = "output"; stderr = ""; exit_code = 0;
                       truncated = false },
                     None))
          in
          let run =
            ok
              (Agent_loop.run_tools ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~id ~prompt:"current" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (run.Agent_loop.model_calls = 2);
          let turns = List.rev !received_messages in
          assert
            (not
               (List.exists
                  (fun message ->
                    contains (Yojson.Basic.to_string message.Context.content)
                      "compacted into")
                  (List.hd turns)));
          assert
            (List.exists
               (fun message ->
                 contains (Yojson.Basic.to_string message.Context.content)
                   "compacted into")
               (List.nth turns 1));
          let session = ok (store.read ~id) in
          assert
            (List.exists (fun entry -> entry.Session.kind = "compaction")
               session.Session.entries)))

let test_auto_compact_usage_fallback_requires_single_call () =
  let run_case model_calls =
    with_temp_dir (fun directory ->
        with_auto_compact_env "true" "50" "1" (fun () ->
            let id = "auto-usage-fallback" in
            let store = Store.jsonl ~session_dir:directory in
            let _ = ok (store.create ~id ~cwd:"/tmp/work") in
            List.iter
              (fun (role, text) ->
                let _ = ok (store.append_message ~id ~role ~text) in
                ())
              ["user", "one"; "assistant", "two"; "user", "three";
               "assistant", "four"];
            let usage =
              { Model.empty_usage with Model.prompt_tokens = Some 600 }
            in
            let _ = ok (store.append_usage ~id ~model_calls ~usage) in
            let received = ref [] in
            let config =
              { injected_model_config with Model.context_window = Some 1_000 }
            in
            let model = chat_capability config received in
            let _ = ok (Agent_loop.run_chat ~model ~store ~id ~prompt:"current") in
            ok (store.read ~id)))
  in
  let single_call = run_case 1 in
  assert
    (List.exists (fun entry -> entry.Session.kind = "compaction")
       single_call.Session.entries);
  let aggregate = run_case 2 in
  assert
    (not
       (List.exists (fun entry -> entry.Session.kind = "compaction")
          aggregate.Session.entries))

let test_auto_compact_store_nothing_is_noop () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "50" "1" (fun () ->
          let id = "auto-store-nothing" in
          let base = Store.jsonl ~session_dir:directory in
          let _ = ok (base.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation base id;
          let store =
            { base with
              Store.compact_auto_unlocked =
                (fun ~id:_ ~keep_user_turns:_ -> Error "nothing to compact");
              Store.compact_auto_with_summary_unlocked =
                (fun ~id:_ ~keep_user_turns:_ ~summary:_ ->
                  Error "nothing to compact") }
          in
          let received = ref [] in
          let config =
            { injected_model_config with Model.context_window = Some 100 }
          in
          let model = chat_capability config received in
          let reply = ok (Agent_loop.run_chat ~model ~store ~id ~prompt:"current") in
          assert (reply = "chat reply");
          let session = ok (base.read ~id) in
          assert
            (not
               (List.exists (fun entry -> entry.Session.kind = "compaction")
                  session.Session.entries))))

let test_auto_compact_tool_run_has_one_attempt () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "99" "1" (fun () ->
          let id = "auto-tool-once" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation store id;
          let call_1 =
            { Model.argument_error = None; Model.id = "call-auto-1"; name = "injected"; arguments = `Assoc [] }
          in
          let call_2 =
            { Model.argument_error = None; Model.id = "call-auto-2"; name = "injected"; arguments = `Assoc [] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None; tool_calls = [call_1]; usage = Model.empty_usage; finish_reason = None };
                { Model.text = ""; thinking = None; tool_calls = [call_2]; usage = Model.empty_usage; finish_reason = None };
                { Model.text = "done"; thinking = None; tool_calls = []; usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let config =
            { injected_model_config with Model.context_window = Some 1 }
          in
          let model =
            { (injected_model_capability ~responses ~completions
                 ~received_schemas ~received_messages) with
              Model.config = config }
          in
          let tools =
            injected_tools_capability
              ~execute_detailed:
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                  Ok
                    ({ Tool.stdout = "output"; stderr = ""; exit_code = 0;
                       truncated = false },
                     None))
          in
          let events = ref [] in
          let run =
            ok
              (Agent_loop.run_tools_with_system_prompt_and_metadata_and_compaction_callback
                 ~system_prompt:"" ~metadata:None ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~on_context_compacted:(fun event -> events := event :: !events)
                 ~id ~prompt:"go" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (run.Agent_loop.model_calls = 3);
          assert (List.length !events = 1);
          (* A one-token window keeps the compacted projection above threshold. *)
          List.iter
            (fun messages ->
              assert
                (List.exists
                   (fun message ->
                     contains (Yojson.Basic.to_string message.Context.content)
                       "compacted into")
                   messages))
            (List.rev !received_messages);
          let session = ok (store.read ~id) in
          assert
            (List.fold_left
               (fun count entry ->
                 if entry.Session.kind = "compaction" then count + 1 else count)
               0 session.Session.entries = 1)))

let test_manual_compaction_consumes_auto_attempt () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "99" "0" (fun () ->
          let id = "manual-then-auto" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let _ = ok (store.append_message ~id ~role:"user" ~text:"prior") in
          let _ = ok (store.append_message ~id ~role:"assistant" ~text:"answer") in
          let call =
            { Model.argument_error = None; Model.id = "manual-compact"; name = "compact_context";
              arguments = `Assoc ["keep_user_turns", `Int 1] }
          in
          let ordinary_call =
            { Model.argument_error = None; Model.id = "ordinary"; name = "ordinary"; arguments = `Assoc [] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None;
                  tool_calls = [call; ordinary_call]; usage = Model.empty_usage; finish_reason = None };
                { Model.text = "done"; thinking = None; tool_calls = [];
                  usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let config =
            { injected_model_config with Model.context_window = Some 1 }
          in
          let model =
            { (injected_model_capability ~responses ~completions
                 ~received_schemas ~received_messages) with
              Model.config = config }
          in
          let tools =
            compact_tools_capability
              ~execute_detailed:
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call ->
                  if call.Model.name = "ordinary" then
                    Ok
                      ({ Tool.stdout = "ordinary output"; stderr = "";
                         exit_code = 0; truncated = false },
                       None)
                  else Error "unexpected non-compact tool")
          in
          let events = ref [] in
          let run =
            ok
              (Agent_loop.run_tools_with_system_prompt_and_metadata_and_compaction_callback
                 ~system_prompt:"" ~metadata:None ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~on_context_compacted:(fun event -> events := event :: !events)
                 ~id ~prompt:"current" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (run.Agent_loop.model_calls = 2);
          assert (List.length !events = 1);
          assert (List.length run.Agent_loop.tool_results = 2);
          let session = ok (store.read ~id) in
          assert
            (List.fold_left
               (fun count entry ->
                 if entry.Session.kind = "compaction" then count + 1 else count)
               0 session.Session.entries = 1)))

let test_compact_context_runs_after_current_appends () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "false" "85" "1" (fun () ->
          let id = "compact-after-appends" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let _ = ok (store.append_message ~id ~role:"user" ~text:"prior") in
          let _ = ok (store.append_message ~id ~role:"assistant" ~text:"prior answer") in
          let call =
            { Model.argument_error = None; Model.id = "compact-current"; name = "compact_context";
              arguments = `Assoc ["keep_user_turns", `Int 1] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None; tool_calls = [call]; usage = Model.empty_usage; finish_reason = None };
                { Model.text = "done"; thinking = None; tool_calls = []; usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let model =
            injected_model_capability ~responses ~completions ~received_schemas
              ~received_messages
          in
          let tools =
            compact_tools_capability
              ~execute_detailed:
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                  Error "unexpected non-compact tool")
          in
          let events = ref [] in
          let durable_at_event = ref None in
          let run =
            ok
              (Agent_loop.run_tools_with_system_prompt_and_metadata_and_compaction_callback
                 ~system_prompt:"" ~metadata:None ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~on_context_compacted:(fun event ->
                   events := event :: !events;
                   durable_at_event :=
                     Some (ok (Context.messages (ok (store.read ~id)))))
                 ~id ~prompt:"current" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (List.length !events = 1);
          let second_turn = List.nth (List.rev !received_messages) 1 in
          assert (List.length second_turn = 4);
          assert (roles second_turn = ["user"; "user"; "assistant"; "toolResult"]);
          assert
            (contains
               (Yojson.Basic.to_string (List.nth second_turn 0).Context.content)
               "compacted into");
          assert
            (contains
               (Yojson.Basic.to_string (List.nth second_turn 1).Context.content)
               "current");
          assert
            (not
               (contains
                  (Yojson.Basic.to_string (List.nth second_turn 1).Context.content)
                  "prior"));
          assert ((List.nth second_turn 2).Context.tool_calls <> []);
          assert
            (List.length
               (List.filter
                  (fun message ->
                    contains (Yojson.Basic.to_string message.Context.content) "prior")
                  second_turn) = 1);
          let messages = Option.get !durable_at_event in
          assert (roles messages = ["user"; "user"; "assistant"; "toolResult"])))

let test_compact_context_duplicate_ids_rejected_before_execution () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "false" "85" "1" (fun () ->
          let id = "compact-duplicate" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let call id =
            { Model.argument_error = None; Model.id = id; name = "compact_context"; arguments = `Assoc [] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None;
                  tool_calls = [call "duplicate"; call "duplicate"];
                  usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let model =
            injected_model_capability ~responses ~completions ~received_schemas
              ~received_messages
          in
          let tools =
            compact_tools_capability
              ~execute_detailed:
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                  Error "unexpected tool execution")
          in
          let events = ref [] in
          let run =
            ok
              (Agent_loop.run_tools_with_system_prompt_and_metadata_and_compaction_callback
                 ~system_prompt:"" ~metadata:None ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~on_context_compacted:(fun event -> events := event :: !events)
                 ~id ~prompt:"current" ~max_turns:5)
          in
          assert (run.Agent_loop.error = Some "duplicate tool call id duplicate");
          assert (run.Agent_loop.model_calls = 1);
          assert (run.Agent_loop.tool_results = []);
          assert (!events = []);
          let session = ok (store.read ~id) in
          assert
            (not
               (List.exists (fun entry -> entry.Session.kind = "compaction")
                  session.Session.entries))))

let test_compact_context_batch_order_is_preserved () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "false" "85" "1" (fun () ->
          let id = "compact-batch-order" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let _ = ok (store.append_message ~id ~role:"user" ~text:"prior") in
          let _ = ok (store.append_message ~id ~role:"assistant" ~text:"answer") in
          let first =
            { Model.argument_error = None; Model.id = "first"; name = "injected"; arguments = `Assoc [] }
          in
          let second =
            { Model.argument_error = None; Model.id = "second"; name = "compact_context";
              arguments = `Assoc ["keep_user_turns", `Int 1] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None; tool_calls = [first; second];
                  usage = Model.empty_usage; finish_reason = None };
                { Model.text = "done"; thinking = None; tool_calls = []; usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let model =
            injected_model_capability ~responses ~completions ~received_schemas
              ~received_messages
          in
          let executed = ref [] in
          let tools =
            compact_tools_capability
              ~execute_detailed:
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call ->
                  executed := call.Model.id :: !executed;
                  Ok
                    ({ Tool.stdout = "first output"; stderr = ""; exit_code = 0;
                       truncated = false },
                     None))
          in
          let callback_order = ref [] in
          let run =
            ok
              (Agent_loop.run_tools ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ())
                 ~on_tool_result:(fun (call_id, _, _, _) ->
                   callback_order := call_id :: !callback_order)
                 ~id ~prompt:"current" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (List.rev !executed = ["first"]);
          assert (List.rev !callback_order = ["first"; "second"])))

let test_model_compact_context_tool () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "false" "85" "1" (fun () ->
          let id = "model-compact" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation store id;
          let call =
            { Model.argument_error = None; Model.id = "compact-call"; name = "compact_context";
              arguments = `Assoc ["keep_user_turns", `Int 1] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = Some "compact reasoning"; tool_calls = [call]; usage = Model.empty_usage; finish_reason = None };
                { Model.text = "done"; thinking = None; tool_calls = []; usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let model =
            injected_model_capability ~responses ~completions ~received_schemas
              ~received_messages
          in
          let tools : Agent_loop.tool_capability =
            { schemas = Tools.schemas;
              execute_detailed =
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                  Error "compact_context must be intercepted");
              output_text = Tools.output_text }
          in
          let callbacks = ref [] in
          let events = ref [] in
          let callback_order = ref [] in
          let run =
            ok
              (Agent_loop.run_tools_with_thinking_and_compaction_callbacks
                 ~system_prompt:"" ~metadata:None ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ())
                 ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
                 ~on_thinking_delta:(fun delta ->
                   callback_order := ("thinking:" ^ delta) :: !callback_order)
                 ~on_context_compacted:(fun event ->
                   events := event :: !events;
                   callback_order := ("compacted:" ^ event.Agent_loop.entry_id) :: !callback_order)
                 ~id ~prompt:"go" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (run.Agent_loop.model_calls = 2);
          assert (List.length !events = 1);
          let order = List.rev !callback_order in
          assert (List.length order = 2);
          assert (String.starts_with ~prefix:"thinking:" (List.hd order));
          assert (contains (List.hd order) "compact reasoning");
          assert (String.starts_with ~prefix:"compacted:" (List.nth order 1));
          let callback =
            List.find
              (fun (call_id, _, _, _) -> call_id = "compact-call")
              (List.rev !callbacks)
          in
          assert
            (match callback with
             | _, _, Some details, Some summary ->
               summary = "compact_context keep_user_turns=1 (ok)"
               && (match Boilerplate.Util.field "entryId" details with
                   | Some (`String entry_id) -> entry_id <> ""
                   | _ -> false)
             | _ -> false);
          let session = ok (store.read ~id) in
          assert
            (List.exists (fun entry -> entry.Session.kind = "compaction")
               session.Session.entries);
          let turns = List.rev !received_messages in
          let second_turn = List.nth turns 1 in
          assert
            (List.exists
               (fun message ->
                 contains (Yojson.Basic.to_string message.Context.content)
                   "compacted into")
               second_turn)))

let test_model_compact_context_rejects_invalid_keep_counts () =
  let check arguments =
    with_temp_dir (fun directory ->
        with_auto_compact_env "false" "85" "1" (fun () ->
            let id = "compact-invalid-keep" in
            let store = Store.jsonl ~session_dir:directory in
            let _ = ok (store.create ~id ~cwd:"/tmp/work") in
            let call =
              { Model.argument_error = None; Model.id = "invalid-keep"; name = "compact_context";
                arguments }
            in
            let responses =
              ref
                [ { Model.text = ""; thinking = None; tool_calls = [call];
                    usage = Model.empty_usage; finish_reason = None };
                  { Model.text = "recovered"; thinking = None; tool_calls = [];
                    usage = Model.empty_usage; finish_reason = None } ]
            in
            let completions = ref 0 in
            let received_schemas = ref [] in
            let received_messages = ref [] in
            let model =
              injected_model_capability ~responses ~completions ~received_schemas
                ~received_messages
            in
            let tools =
              compact_tools_capability
                ~execute_detailed:
                  (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                    Error "unexpected tool execution")
            in
            let callbacks = ref [] in
            let run =
              ok
                (Agent_loop.run_tools ~model ~store ~tools
                   ~provider_model:"injected/provider" ~models_path:"models.json"
                   ~on_text_delta:(fun _ -> ())
                   ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
                   ~id ~prompt:"current" ~max_turns:5)
            in
            assert (run.Agent_loop.error = None);
            assert (run.Agent_loop.model_calls = 2);
            let _, _, _, summary =
              List.find
                (fun (call_id, _, _, _) -> call_id = "invalid-keep")
                (List.rev !callbacks)
            in
            assert (summary = Some "compact_context keep_user_turns=invalid (exit 1)");
            let session = ok (store.read ~id) in
            let messages = ok (Context.messages session) in
            let result =
              List.find (fun message -> message.Context.role = "toolResult") messages
            in
            assert
              (contains
                 (Yojson.Basic.to_string result.Context.content)
                 "non-negative integer")))
  in
  check (`Assoc ["keep_user_turns", `String "1"]);
  check (`Assoc ["keep_user_turns", `Int (-1)])

let test_model_compact_context_failure_allows_retry () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "false" "85" "1" (fun () ->
          let id = "model-compact-empty" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let _ = ok (store.append_message ~id ~role:"user" ~text:"only") in
          let call =
            { Model.argument_error = None; Model.id = "compact-empty"; name = "compact_context";
              arguments = `Assoc ["keep_user_turns", `Int 2] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None; tool_calls = [call]; usage = Model.empty_usage; finish_reason = None };
                { Model.text = "recovered"; thinking = None; tool_calls = []; usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let model =
            injected_model_capability ~responses ~completions ~received_schemas
              ~received_messages
          in
          let tools : Agent_loop.tool_capability =
            { schemas = Tools.schemas;
              execute_detailed =
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                  Error "compact_context must be intercepted");
              output_text = Tools.output_text }
          in
          let callbacks = ref [] in
          let run =
            ok
              (Agent_loop.run_tools ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ())
                 ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
                 ~id ~prompt:"go" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (run.Agent_loop.model_calls = 2);
          let callback =
            List.find
              (fun (call_id, _, _, _) -> call_id = "compact-empty")
              (List.rev !callbacks)
          in
          assert
            (match callback with
             | _, _, _, Some summary -> summary = "compact_context keep_user_turns=2 (exit 1)"
             | _ -> false);
          let session = ok (store.read ~id) in
          let messages = ok (Context.messages session) in
          let result =
            List.find (fun message -> message.Context.role = "toolResult") messages
          in
          assert (contains (Yojson.Basic.to_string result.Context.content) "nothing to compact")))

let test_model_compact_context_store_failure_is_fatal () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "false" "85" "1" (fun () ->
          let id = "model-compact-store-failure" in
          let base = Store.jsonl ~session_dir:directory in
          let _ = ok (base.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation base id;
          let store =
            { base with
              Store.compact_auto_unlocked =
                (fun ~id:_ ~keep_user_turns:_ ->
                  Error "injected compaction failure");
              Store.compact_auto_with_summary_unlocked =
                (fun ~id:_ ~keep_user_turns:_ ~summary:_ ->
                  Error "injected compaction failure") }
          in
          let call =
            { Model.argument_error = None; Model.id = "compact-store-failure"; name = "compact_context";
              arguments = `Assoc [] }
          in
          let responses =
            ref
              [ { Model.text = ""; thinking = None; tool_calls = [call]; usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let model =
            injected_model_capability ~responses ~completions ~received_schemas
              ~received_messages
          in
          let tools : Agent_loop.tool_capability =
            { schemas = Tools.schemas;
              execute_detailed =
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                  Error "compact_context must be intercepted");
              output_text = Tools.output_text }
          in
          match
            Agent_loop.run_tools ~model ~store ~tools
              ~provider_model:"injected/provider" ~models_path:"models.json"
              ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
              ~id ~prompt:"go" ~max_turns:5
          with
          | Ok run ->
            assert (run.Agent_loop.error = Some "injected compaction failure");
            assert (run.Agent_loop.model_calls = 1);
            assert (!completions = 1)
          | Error error -> failwith ("unexpected outer error: " ^ error)))

let test_auto_compact_ignores_thinking_for_estimate_and_summary () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "50" "1" (fun () ->
          let id = "auto-thinking-projection" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          let reasoning = "reasoning-secret" ^ String.make 4000 'r' in
          let _ =
            ok
              (store.with_run_lock ~id (fun () ->
                   List.iter
                     (fun (role, text) ->
                       let thinking =
                         if role = "assistant" then Some reasoning else None
                       in
                       let _ =
                         ok
                           (store.append_message_with_thinking_unlocked ~id ~role
                              ~text ~thinking)
                       in
                       ())
                     ["user", "one"; "assistant", "answer one";
                      "user", "two"; "assistant", "answer two"];
                   Ok ()))
          in
          let received = ref [] in
          let config =
            { injected_model_config with Model.context_window = Some 100 }
          in
          let model = chat_capability config received in
          let _ = ok (Agent_loop.run_chat ~model ~store ~id ~prompt:"current") in
          let session = ok (store.read ~id) in
          assert
            (not
               (List.exists (fun entry -> entry.Session.kind = "compaction")
                  session.Session.entries));
          assert
            (List.exists
               (fun message -> message.Context.thinking = Some reasoning)
               !received);
          let _ = ok (store.compact_auto ~id ~keep_user_turns:0) in
          let session = ok (store.read ~id) in
          let compaction =
            List.find (fun entry -> entry.Session.kind = "compaction")
              session.Session.entries
          in
          match Boilerplate.Util.field "summary" (Session.json compaction) with
          | Some (`String summary) ->
            assert (not (contains summary "reasoning-secret"));
            assert (contains summary "answer one")
          | _ -> failwith "compaction summary is missing"))

let test_compaction_uses_model_summary () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "50" "1" (fun () ->
          let id = "model-summary" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation store id;
          let summary_requests = ref [] in
          let calls = ref 0 in
          let config =
            { injected_model_config with Model.context_window = Some 100 }
          in
          let model : Model.capability =
            { Model.config;
              complete = (fun ~messages:_ -> Error "unexpected complete");
              complete_detailed =
                (fun ~on_text_delta:_ ~messages ~tools:_ ->
                  incr calls;
                  if is_compaction_summary_request messages then (
                    summary_requests := messages :: !summary_requests;
                    Ok
                      { Model.text = "## Goals\n- preserve exact value 42";
                        thinking = None; tool_calls = [];
                        usage =
                          { Model.empty_usage with
                            Model.completion_tokens = Some 7 }; finish_reason = None })
                  else
                    Ok
                      { Model.text = "reply"; thinking = None; tool_calls = [];
                        usage =
                          { Model.empty_usage with
                            Model.prompt_tokens = Some 10 }; finish_reason = None });
              complete_detailed_with_thinking =
                (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
                  Error "unexpected thinking completion") }
          in
          let metadata : Boilerplate.Model_profile.metadata =
            { provider = "injected"; model_id = "model"; profile = None;
              thinking = "off" }
          in
          let reply =
            ok
              (Agent_loop.run_chat_with_system_prompt_and_metadata
                 ~system_prompt:"" ~metadata ~model ~store ~id
                 ~prompt:"current")
          in
          assert (reply = "reply");
          assert (!calls = 2);
          assert (List.length !summary_requests = 1);
          let session = ok (store.read ~id) in
          let compaction =
            List.find (fun entry -> entry.Session.kind = "compaction")
              session.Session.entries
          in
          let summary =
            match Boilerplate.Util.field "summary" (Session.json compaction) with
            | Some (`String summary) -> summary
            | _ -> failwith "compaction summary is missing"
          in
          assert (contains summary "## Goals");
          assert (contains summary "preserve exact value 42");
          assert (contains summary Boilerplate.Compaction.recovery_note);
          let usage_entries =
            List.filter (fun entry -> entry.Session.kind = "usage")
              session.Session.entries
          in
          let usage = List.hd (List.rev usage_entries) in
          let usage_json = Session.json usage in
          assert (Boilerplate.Util.field "modelCalls" usage_json = Some (`Int 2));
          assert (contains (Yojson.Basic.to_string usage_json) "\"completionTokens\":7")))

let test_compaction_empty_model_summary_counts_usage () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "50" "1" (fun () ->
          let id = "empty-model-summary" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation store id;
          let calls = ref 0 in
          let config =
            { injected_model_config with Model.context_window = Some 100 }
          in
          let model : Model.capability =
            { Model.config;
              complete = (fun ~messages:_ -> Error "unexpected complete");
              complete_detailed =
                (fun ~on_text_delta:_ ~messages ~tools:_ ->
                  incr calls;
                  if is_compaction_summary_request messages then
                    Ok
                      { Model.text = "   "; thinking = None; tool_calls = [];
                        usage =
                          { Model.empty_usage with
                            Model.completion_tokens = Some 5 };
                        finish_reason = None }
                  else
                    Ok
                      { Model.text = "reply"; thinking = None; tool_calls = [];
                        usage =
                          { Model.empty_usage with
                            Model.prompt_tokens = Some 10 };
                        finish_reason = None });
              complete_detailed_with_thinking =
                (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
                  Error "unexpected thinking completion") }
          in
          let metadata : Boilerplate.Model_profile.metadata =
            { provider = "injected"; model_id = "model"; profile = None;
              thinking = "off" }
          in
          let reply =
            ok
              (Agent_loop.run_chat_with_system_prompt_and_metadata
                 ~system_prompt:"" ~metadata ~model ~store ~id
                 ~prompt:"current")
          in
          assert (reply = "reply");
          assert (!calls = 2);
          let session = ok (store.read ~id) in
          let compaction =
            List.find (fun entry -> entry.Session.kind = "compaction")
              session.Session.entries
          in
          let summary =
            match Boilerplate.Util.field "summary" (Session.json compaction) with
            | Some (`String summary) -> summary
            | _ -> failwith "compaction summary is missing"
          in
          assert (contains summary "answer one");
          assert (contains summary Boilerplate.Compaction.recovery_note);
          let usage_entries =
            List.filter (fun entry -> entry.Session.kind = "usage")
              session.Session.entries
          in
          let usage = List.hd (List.rev usage_entries) in
          let usage_json = Session.json usage in
          assert (Boilerplate.Util.field "modelCalls" usage_json = Some (`Int 2));
          assert (contains (Yojson.Basic.to_string usage_json) "\"completionTokens\":5")))

let test_tool_run_compaction_uses_model_summary () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "50" "1" (fun () ->
          let id = "tool-model-summary" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation store id;
          let calls = ref 0 in
          let config =
            { injected_model_config with Model.context_window = Some 100 }
          in
          let model : Model.capability =
            { Model.config;
              complete = (fun ~messages:_ -> Error "unexpected complete");
              complete_detailed =
                (fun ~on_text_delta:_ ~messages ~tools:_ ->
                  incr calls;
                  if is_compaction_summary_request messages then
                    Ok
                      { Model.text = "## Findings\n- exact tool value";
                        thinking = None; tool_calls = [];
                        usage =
                          { Model.empty_usage with
                            Model.completion_tokens = Some 3 };
                        finish_reason = None }
                  else
                    Ok
                      { Model.text = "done"; thinking = None; tool_calls = [];
                        usage =
                          { Model.empty_usage with
                            Model.prompt_tokens = Some 5 };
                        finish_reason = None });
              complete_detailed_with_thinking =
                (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
                  Error "unexpected thinking completion") }
          in
          let tools =
            injected_tools_capability
              ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                Error "unexpected tool execution")
          in
          let run =
            ok
              (Agent_loop.run_tools ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~id ~prompt:"current" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (run.Agent_loop.reply = Some "done");
          assert (!calls = 2);
          assert (run.Agent_loop.model_calls = 2);
          assert (run.Agent_loop.usage.Model.prompt_tokens = Some 5);
          assert (run.Agent_loop.usage.Model.completion_tokens = Some 3);
          let session = ok (store.read ~id) in
          let compaction =
            List.find (fun entry -> entry.Session.kind = "compaction")
              session.Session.entries
          in
          let summary =
            match Boilerplate.Util.field "summary" (Session.json compaction) with
            | Some (`String summary) -> summary
            | _ -> failwith "compaction summary is missing"
          in
          assert (contains summary "exact tool value");
          let usage_entries =
            List.filter (fun entry -> entry.Session.kind = "usage")
              session.Session.entries
          in
          let usage_json = Session.json (List.hd (List.rev usage_entries)) in
          assert (Boilerplate.Util.field "modelCalls" usage_json = Some (`Int 2))))

let test_output_limit_retry_preserves_provider_prompt_tokens () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "true" "50" "1" (fun () ->
          let id = "retry-provider-usage" in
          let store = Store.jsonl ~session_dir:directory in
          let _ = ok (store.create ~id ~cwd:"/tmp/work") in
          seed_long_conversation store id;
          let config =
            { injected_model_config with Model.context_window = Some 1_000 }
          in
          let responses =
            ref
              [ { Model.text = "partial"; thinking = None; tool_calls = [];
                  usage =
                    { Model.empty_usage with
                      Model.prompt_tokens = Some 600 };
                  finish_reason = Some "length" };
                { Model.text = "done"; thinking = None; tool_calls = [];
                  usage = Model.empty_usage; finish_reason = None } ]
          in
          let completions = ref 0 in
          let received_schemas = ref [] in
          let received_messages = ref [] in
          let model =
            { (injected_model_capability ~responses ~completions
                 ~received_schemas ~received_messages) with
              Model.config = config }
          in
          let tools =
            injected_tools_capability
              ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                Error "unexpected tool execution")
          in
          let run =
            ok
              (Agent_loop.run_tools ~model ~store ~tools
                 ~provider_model:"injected/provider" ~models_path:"models.json"
                 ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                 ~id ~prompt:"current" ~max_turns:5)
          in
          assert (run.Agent_loop.error = None);
          assert (run.Agent_loop.reply = Some "done");
          assert (run.Agent_loop.model_calls = 2);
          let session = ok (store.read ~id) in
          assert
            (List.exists (fun entry -> entry.Session.kind = "compaction")
               session.Session.entries)))

let run_steering_case ~responses ~steering_texts ~follow_up_texts ~max_turns =
  with_temp_dir (fun directory ->
      let id = "steering" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let responses = ref responses in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Ok
                ({ Tool.stdout = "tool output"; stderr = ""; exit_code = 0;
                   truncated = false },
                 None))
      in
      let steering =
        ref (List.map (fun text -> `String text) steering_texts)
      in
      let follow_up =
        ref (List.map (fun text -> `String text) follow_up_texts)
      in
      let delivered = ref [] in
      let run =
        ok
          (Agent_loop.run_tools_with_thinking_and_compaction_callbacks_content_and_queue_drain
             ~drain_queues:(make_test_queue_drain steering follow_up delivered)
             ~on_thinking_delta:(fun _ -> ()) ~on_context_compacted:(fun _ -> ())
             ~system_prompt:"" ~metadata:None ~model ~store ~tools
             ~provider_model:"injected/model" ~models_path:"models.json"
             ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
             ~on_tool_call:(fun _ -> ()) ~id ~prompt_content:(`String "go") ~max_turns)
      in
      let session = ok (store.read ~id) in
      let durable_messages = ok (Context.messages session) in
      run, List.rev !received_messages, durable_messages, !delivered, !completions)

let test_steering_after_tool_results () =
  let call =
    { Model.argument_error = None; Model.id = "call-steer"; name = "injected"; arguments = `Assoc [] }
  in
  let responses =
    [ { Model.text = ""; thinking = None; tool_calls = [call];
        usage = Model.empty_usage; finish_reason = None };
      { Model.text = "done"; thinking = None; tool_calls = [];
        usage = Model.empty_usage; finish_reason = None } ]
  in
  let run, turns, durable, delivered, completions =
    run_steering_case ~responses ~steering_texts:["one"; "two"]
      ~follow_up_texts:[] ~max_turns:5
  in
  assert (run.Agent_loop.reply = Some "done");
  assert (completions = 2);
  assert (delivered = [`String "one"; `String "two"]);
  assert (roles (List.nth turns 1)
            = ["user"; "assistant"; "toolResult"; "user"; "user"]);
  assert (roles durable
            = ["user"; "assistant"; "toolResult"; "user"; "user"; "assistant"])

let test_steering_after_no_tool_response () =
  let responses =
    [ { Model.text = "interim"; thinking = None; tool_calls = [];
        usage = Model.empty_usage; finish_reason = None };
      { Model.text = "final"; thinking = None; tool_calls = [];
        usage = Model.empty_usage; finish_reason = None } ]
  in
  let run, turns, durable, delivered, completions =
    run_steering_case ~responses ~steering_texts:["redirect"] ~follow_up_texts:[]
      ~max_turns:5
  in
  assert (run.Agent_loop.reply = Some "final");
  assert (completions = 2);
  assert (delivered = [`String "redirect"]);
  assert (roles (List.nth turns 1) = ["user"; "assistant"; "user"]);
  assert (roles durable = ["user"; "assistant"; "user"; "assistant"])

let test_follow_up_waits_for_tool_work () =
  let call =
    { Model.argument_error = None; Model.id = "call-follow"; name = "injected"; arguments = `Assoc [] }
  in
  let responses =
    [ { Model.text = ""; thinking = None; tool_calls = [call];
        usage = Model.empty_usage; finish_reason = None };
      { Model.text = "interim"; thinking = None; tool_calls = [];
        usage = Model.empty_usage; finish_reason = None };
      { Model.text = "final"; thinking = None; tool_calls = [];
        usage = Model.empty_usage; finish_reason = None } ]
  in
  let run, turns, durable, delivered, completions =
    run_steering_case ~responses ~steering_texts:[] ~follow_up_texts:["later"]
      ~max_turns:5
  in
  assert (run.Agent_loop.reply = Some "final");
  assert (completions = 3);
  assert (delivered = [`String "later"]);
  assert (roles (List.nth turns 1) = ["user"; "assistant"; "toolResult"]);
  assert (roles (List.nth turns 2)
            = ["user"; "assistant"; "toolResult"; "assistant"; "user"]);
  assert (roles durable
            = ["user"; "assistant"; "toolResult"; "assistant"; "user"; "assistant"])

let test_final_turn_with_steering_reports_max_turns () =
  let responses =
    [ { Model.text = "final"; thinking = None; tool_calls = [];
        usage = Model.empty_usage; finish_reason = None } ]
  in
  let run, _, durable, delivered, completions =
    run_steering_case ~responses ~steering_texts:["redirect"]
      ~follow_up_texts:[] ~max_turns:1
  in
  assert (run.Agent_loop.reply = None);
  assert (run.Agent_loop.error = Some "tool loop exceeded 1 model turns");
  assert (completions = 1);
  assert (delivered = []);
  assert (durable = [])

let test_final_turn_without_steering_succeeds () =
  let responses =
    [ { Model.text = "final"; thinking = None; tool_calls = [];
        usage = Model.empty_usage; finish_reason = None } ]
  in
  let run, _, durable, delivered, completions =
    run_steering_case ~responses ~steering_texts:[] ~follow_up_texts:[]
      ~max_turns:1
  in
  assert (run.Agent_loop.reply = Some "final");
  assert (run.Agent_loop.error = None);
  assert (completions = 1);
  assert (delivered = []);
  assert (roles durable = ["user"; "assistant"])

let test_state_tool_uses_effective_metadata () =
  with_temp_dir (fun directory ->
      let id = "state-tool" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let call =
        { Model.argument_error = None; Model.id = "call-state"; name = "state"; arguments = `Assoc [] }
      in
      let usage =
        { Model.prompt_tokens = Some 10; completion_tokens = Some 2;
          total_tokens = Some 12; cached_prompt_tokens = Some 1;
          cache_creation_tokens = Some 0; cost = None }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [call];
              usage; finish_reason = None };
            { Model.text = "done"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let received_messages = ref [] in
      let model =
        injected_model_capability ~responses ~completions ~received_schemas
          ~received_messages
      in
      let tools =
        compact_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              failwith "state tool should be intercepted")
      in
      let metadata =
        { Boilerplate.Model_profile.provider = "local"; model_id = "model";
          profile = Some "routine"; thinking = "high" }
      in
      let run =
        ok
          (Agent_loop.run_tools_with_system_prompt_and_metadata
             ~system_prompt:"system" ~metadata:(Some metadata) ~model ~store
             ~tools ~provider_model:"local/model" ~models_path:"models.json"
             ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ()) ~id
             ~prompt:"show state" ~max_turns:5)
      in
      assert (run.Agent_loop.reply = Some "done");
      let session = ok (store.read ~id) in
      let messages = ok (Context.messages session) in
      let tool_result =
        List.find
          (fun message -> message.Context.role = "toolResult")
          messages
      in
      let text = Yojson.Basic.to_string tool_result.Context.content in
      assert (contains text "sessionId");
      assert (contains text "state-tool");
      assert (contains text "local");
      assert (contains text "routine");
      assert (contains text "high");
      assert (contains text "modelCalls");
      assert (contains text "totalTokens");
      assert (contains text "12"))

let recovery_response ?(text = "") ?(calls = []) ?(finish_reason = None)
    ?(usage = Model.empty_usage) () =
  { Model.text = text; thinking = None; tool_calls = calls; usage; finish_reason }

let recovery_usage prompt completion total =
  { Model.prompt_tokens = Some prompt; completion_tokens = Some completion;
    total_tokens = Some total; cached_prompt_tokens = None;
    cache_creation_tokens = None; cost = None }

let recovery_call id arguments =
  { Model.argument_error = None; Model.id = id; name = "injected"; arguments }

let run_recovery_case ?(max_turns = 8) ?(output_limit_retries = "6")
    ?(max_identical_tool_failures = "0") directory ~responses ~execute_detailed =
  with_env "BOILERPLATE_OUTPUT_LIMIT_RETRIES" (Some output_limit_retries) (fun () ->
    with_env "BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES"
      (Some max_identical_tool_failures) (fun () ->
        let id = "recovery" in
        let store = Store.jsonl ~session_dir:directory in
        let _ = ok (store.create ~id ~cwd:"/tmp/work") in
        let responses = ref responses in
        let completions = ref 0 in
        let received_schemas = ref [] in
        let received_messages = ref [] in
        let model =
          injected_model_capability ~responses ~completions ~received_schemas
            ~received_messages
        in
        let tools = injected_tools_capability ~execute_detailed in
        let run =
          ok
            (Agent_loop.run_tools ~model ~store ~tools
               ~provider_model:"injected/provider" ~models_path:"models.json"
               ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
               ~id ~prompt:"go" ~max_turns)
        in
        run, List.rev !received_messages, !completions))

let test_output_limit_retries_discard_tool_call () =
  with_temp_dir (fun directory ->
      let executions = ref 0 in
      let call = recovery_call "cut-off-call" (`Assoc []) in
      let responses =
        [ recovery_response ~text:"partial" ~calls:[call]
            ~finish_reason:(Some "LeNgTh") ~usage:(recovery_usage 4 2 6) ();
          recovery_response ~text:"done" ~usage:(recovery_usage 3 1 4) () ]
      in
      let run, turns, completions =
        run_recovery_case directory ~responses
          ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
            executions := !executions + 1;
            Ok ({ Tool.stdout = "unexpected"; stderr = ""; exit_code = 0;
                  truncated = false }, None))
      in
      assert (completions = 2);
      assert (!executions = 0);
      assert (run.Agent_loop.reply = Some "done");
      assert (run.Agent_loop.model_calls = 2);
      assert (run.Agent_loop.usage.Model.prompt_tokens = Some 7);
      assert (run.Agent_loop.usage.Model.completion_tokens = Some 3);
      assert (run.Agent_loop.usage.Model.total_tokens = Some 10);
      assert (run.Agent_loop.tool_results = []);
      let feedback = List.hd (List.rev (List.nth turns 1)) in
      assert
        (feedback.Context.content
         = `String
             "Your previous response was discarded because it reached the output token limit. It stopped inside a tool call; split long content or edits into smaller tool calls.");
      let session = ok (Store.read ~session_dir:directory ~id:"recovery") in
      let messages = ok (Context.messages session) in
      assert (roles messages = ["user"; "assistant"]);
      assert
        (not
           (List.exists
              (fun message ->
                contains (Yojson.Basic.to_string message.Context.content) "partial"
                || contains (Yojson.Basic.to_string message.Context.content)
                     "discarded because")
              messages)))

let test_output_limit_feedback_variants () =
  let feedback_for ~text ~calls =
    with_temp_dir (fun directory ->
        let responses =
          [ recovery_response ~text ~calls ~finish_reason:(Some "max_tokens") ();
            recovery_response ~text:"done" () ]
        in
        let _, turns, _ =
          run_recovery_case ~output_limit_retries:"1" directory ~responses
            ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Error "unexpected tool execution")
        in
        let feedback = List.hd (List.rev (List.nth turns 1)) in
        Yojson.Basic.to_string feedback.Context.content)
  in
  let visible = feedback_for ~text:"partial answer" ~calls:[] in
  assert (contains visible "shorter answer");
  assert (contains visible "file with a tool call");
  let empty = feedback_for ~text:"" ~calls:[] in
  assert (contains empty "one concrete next step");
  assert (contains empty "do not restart the analysis")

let test_output_limit_retries_are_bounded () =
  with_temp_dir (fun directory ->
      let executions = ref 0 in
      let first = recovery_call "cut-off-1" (`Assoc []) in
      let second = recovery_call "cut-off-2" (`Assoc []) in
      let responses =
        [ recovery_response ~calls:[first] ~finish_reason:(Some "length") ();
          recovery_response ~calls:[second] ~finish_reason:(Some "max_tokens") ();
          recovery_response ~text:"done" () ]
      in
      let run, turns, completions =
        run_recovery_case ~output_limit_retries:"1" directory ~responses
          ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
            executions := !executions + 1;
            Ok ({ Tool.stdout = "ok"; stderr = ""; exit_code = 0;
                  truncated = false }, None))
      in
      assert (completions = 3);
      assert (!executions = 1);
      assert (run.Agent_loop.reply = Some "done");
      assert (run.Agent_loop.model_calls = 3);
      assert (List.map (fun (id, _, _) -> id) run.Agent_loop.tool_results = ["cut-off-2"]);
      let final_request = List.nth turns 2 in
      assert
        (List.for_all
           (fun message ->
             not (contains (Yojson.Basic.to_string message.Context.content)
                    "discarded because"))
           final_request);
      let session = ok (Store.read ~session_dir:directory ~id:"recovery") in
      let messages = ok (Context.messages session) in
      assert (roles messages = ["user"; "assistant"; "toolResult"; "assistant"]))

let test_text_tool_call_recovery () =
  let expected =
    "Your previous response was discarded because it contained a tool call written as text, which could not be read, so no tool ran. If you meant to call a tool, call it with its arguments as one valid JSON object that matches its input schema. If you meant to show tool-call syntax, put it in a code block."
  in
  List.iter
    (fun text ->
      with_temp_dir (fun directory ->
          let executions = ref 0 in
          let responses =
            [ recovery_response ~text (); recovery_response ~text:"done" () ]
          in
          let run, turns, completions =
            run_recovery_case directory ~responses
              ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
                executions := !executions + 1;
                Ok ({ Tool.stdout = "unexpected"; stderr = ""; exit_code = 0;
                      truncated = false }, None))
          in
          assert (completions = 2);
          assert (!executions = 0);
          assert (run.Agent_loop.reply = Some "done");
          let feedback = List.hd (List.rev (List.nth turns 1)) in
          assert (feedback.Context.content = `String expected)))
    [ "<tool_call>{\"query\":\"x\"}</tool_call>";
      "injected {\"query\":\"x\"}";
      "｜tool_call｜" ]

let test_text_tool_call_code_blocks_do_not_retry () =
  with_temp_dir (fun directory ->
      let text =
        "```text\n<tool_call>{\"query\":\"x\"}</tool_call>\n```\nUse `injected {\"query\":\"x\"}` as syntax.\n`injected\n{\"query\":\"y\"}`"
      in
      let responses = [recovery_response ~text ()] in
      let run, _, completions =
        run_recovery_case directory ~responses
          ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
            Error "unexpected tool execution")
      in
      assert (completions = 1);
      assert (run.Agent_loop.reply = Some text))

let test_text_tool_call_retries_are_bounded () =
  with_temp_dir (fun directory ->
      let responses =
        List.init 4 (fun index ->
            recovery_response
              ~text:(Printf.sprintf "text-%d <tool_call>" index) ())
        @ [recovery_response ~text:"unused" ()]
      in
      let run, _, completions =
        run_recovery_case directory ~responses
          ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
            Error "unexpected tool execution")
      in
      assert (completions = 4);
      assert (run.Agent_loop.reply = Some "text-3 <tool_call>");
      assert (run.Agent_loop.model_calls = 4))

let test_mixed_response_strips_text_markup () =
  let raw_json = "{\"query\":\"raw\"}" in
  let cases =
    [ ("bracket markup",
       "I will read the file now.[TOOL_CALLS]injected[ARGS]" ^ raw_json,
       "I will read the file now.");
      ("closed bracket markup",
       "I will read the file now.[TOOL_CALLS]injected[ARGS]" ^ raw_json
       ^ "[/ARGS][/TOOL_CALLS]",
       "I will read the file now.");
      ("tool_call tag",
       "I will read the file now.<tool_call>" ^ raw_json ^ "</tool_call>",
       "I will read the file now.");
      ("function tag",
       "I will read the file now.<function=injected>" ^ raw_json
       ^ "</function>",
       "I will read the file now.");
      ("malformed payload",
       "I will read the file now.[TOOL_CALLS]injected[ARGS]{\"query\" \"raw\"}",
       "I will read the file now.");
      ("truncated payload",
       "I will read the file now.[TOOL_CALLS]injected[ARGS]{\"query\":\"raw\"",
       "I will read the file now.");
      ("known name and json", "Line one.\ninjected " ^ raw_json ^ "\nLine two.",
       "Line one.\n\nLine two.");
      ("prose mention only", "Use the injected tool with care.",
       "Use the injected tool with care.");
      ("markup inside code",
       "```text\n[TOOL_CALLS]injected[ARGS]" ^ raw_json
       ^ "\n```\nUse `injected {\"query\":\"x\"}` as syntax.",
       "```text\n[TOOL_CALLS]injected[ARGS]" ^ raw_json
       ^ "\n```\nUse `injected {\"query\":\"x\"}` as syntax.");
      (* New cases for additional markers *)
      ("pipe token",
       "I will read the file now.<|tool_call|>" ^ raw_json ^ "<|end|>",
       "I will read the file now.");
      ("function_calls",
       "I will read the file now.<function_calls>[{\"name\":\"injected\",\"arguments\":{\"query\":\"raw\"}}]</function_calls>",
       "I will read the file now.");
      ("invoke",
       "I will read the file now.<invoke name=\"injected\">" ^ raw_json ^ "</invoke>",
       "I will read the file now.");
      ("fullwidth tag",
       "I will read the file now.<｜DCML｜tool_calls>",
       "I will read the file now.");
      ("bare fullwidth",
       "I will read the file now.｜tool_call",
       "I will read the file now.");
      ("unclosed tool_call",
       "I will read the file now.<tool_call>" ^ raw_json,
       "I will read the file now.");
      ("unclosed function",
       "I will read the file now.<function=injected>" ^ raw_json,
       "I will read the file now.");
      ("function marker no bracket",
       "I will read the file now.<function=injected",
       "I will read the file now.");
      ("multiple spans",
       "First.<tool_call>{}</tool_call> Second.<function=injected>{}</function> Third.",
       "First. Second. Third.");
      ("bracket in inline code",
       "Use `[TOOL_CALLS]injected[ARGS]" ^ raw_json ^ "` as syntax.",
       "Use `[TOOL_CALLS]injected[ARGS]" ^ raw_json ^ "` as syntax.");
      ("inline code across lines",
       "Line ` one.\n[TOOL_CALLS]injected[ARGS]" ^ raw_json ^ "\nLine ` two.",
       "Line ` one.\n\nLine ` two.");
      ("closer on later line",
       "Note [TOOL_CALLS] mention.\nMore prose [/TOOL_CALLS] here.",
       "Note  mention.\nMore prose  here.");
      ("multi-line payload",
       "[TOOL_CALLS]injected[ARGS]{\n  \"query\": \"raw\"\n}[/ARGS][/TOOL_CALLS]\nDone.",
       "\nDone.");
      ("payload on next line",
       "I will read the file now.<tool_call>\n" ^ raw_json ^ "\n</tool_call>",
       "I will read the file now.");
      ("standalone closing tag",
       "I will read the file now.</tool_call>",
       "I will read the file now.");
      ("invoke with parameters",
       "I will read the file now.<invoke name=\"injected\">\n<parameter name=\"query\">raw</parameter>\n</invoke>",
       "I will read the file now.\n<parameter name=\"query\">raw</parameter>\n");
      ("both-bars fullwidth",
       "I will read the file now.｜tool_call｜",
       "I will read the file now.");
      ("multi-line pipe with end",
       "I will read the file now.<|tool_call|>\n" ^ raw_json ^ "\n<|end|>",
       "I will read the file now.");
      ("standalone function close",
       "I will read the file now.</function>",
       "I will read the file now.");
      ("standalone function_calls close",
       "I will read the file now.</function_calls>",
       "I will read the file now.");
      ("standalone invoke close",
       "I will read the file now.</invoke>",
       "I will read the file now.") ]
  in
  List.iter
    (fun (_label, text, expected) ->
      with_temp_dir (fun directory ->
          let executed_args_list = ref [] in
          let call =
            recovery_call "mixed-call" (`Assoc ["query", `String "structured"])
          in
          let responses =
            [ recovery_response ~text ~calls:[call] ();
              recovery_response ~text:"done" () ]
          in
          let run, _, completions =
            run_recovery_case directory ~responses
              ~execute_detailed:
                (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:c ->
                  executed_args_list := c.Model.arguments :: !executed_args_list;
                  Ok
                    ({ Tool.stdout = "ok"; stderr = ""; exit_code = 0;
                       truncated = false },
                     None))
          in
          assert (completions = 2);
          assert (run.Agent_loop.reply = Some "done");
          (* Assert exactly one execution with structured arguments *)
          assert (List.length !executed_args_list = 1);
          (match List.hd !executed_args_list with
           | `Assoc fields ->
             let query = List.assoc_opt "query" fields in
             assert (query = Some (`String "structured"))
           | _ -> failwith "expected structured call arguments");
          let session = ok (Store.read ~session_dir:directory ~id:"recovery") in
          let messages = ok (Context.messages session) in
          assert (roles messages = ["user"; "assistant"; "toolResult"; "assistant"]);
          let assistants =
            List.filter (fun (message : Context.message) -> message.role = "assistant")
              messages
          in
          assert (List.map text_blocks assistants = [[expected]; ["done"]])))
    cases


let test_repeated_identical_tool_failures_stop () =
  with_temp_dir (fun directory ->
      let executions = ref 0 in
      let args_1 = `Assoc ["a", `Int 1; "b", `Int 2] in
      let args_2 = `Assoc ["b", `Int 2; "a", `Int 1] in
      let response id arguments =
        recovery_response ~calls:[recovery_call id arguments] ()
      in
      let responses =
        [ response "failure-1" args_1; response "failure-2" args_2;
          response "failure-3" args_1; recovery_response ~text:"unused" () ]
      in
      let run, _, completions =
        run_recovery_case ~max_identical_tool_failures:"3"
          ~output_limit_retries:"0" directory ~responses
          ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
            executions := !executions + 1;
            Ok ({ Tool.stdout = "same failure"; stderr = ""; exit_code = 1;
                  truncated = false }, None))
      in
      assert (completions = 3);
      assert (!executions = 3);
      assert (run.Agent_loop.reply = None);
      assert
        (run.Agent_loop.error
         = Some
             "Stopped this turn because the same tool call failed repeatedly. Send a new message to try a different approach.");
      assert (List.length run.Agent_loop.tool_results = 3);
      assert (run.Agent_loop.model_calls = 3))

let test_different_tool_failures_and_success_reset_guard () =
  with_temp_dir (fun directory ->
      let executions = ref 0 in
      let response id arguments =
        recovery_response ~calls:[recovery_call id arguments] ()
      in
      let one = `Assoc ["value", `Int 1] in
      let two = `Assoc ["value", `Int 2] in
      let responses =
        [ response "failure-1" one; response "failure-2" one;
          response "different-1" two; response "different-2" two;
          response "success" two; response "failure-3" two;
          recovery_response ~text:"done" () ]
      in
      let run, _, completions =
        run_recovery_case ~max_identical_tool_failures:"3"
          ~output_limit_retries:"0" directory ~responses
          ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call ->
            executions := !executions + 1;
            if call.Model.id = "success" then
              Ok ({ Tool.stdout = "ok"; stderr = ""; exit_code = 0;
                    truncated = false }, None)
            else
              Ok ({ Tool.stdout = "same failure"; stderr = ""; exit_code = 1;
                    truncated = false }, None))
      in
      assert (completions = 7);
      assert (!executions = 6);
      assert (run.Agent_loop.reply = Some "done");
      assert (run.Agent_loop.error = None))

let test_tool_recovery_env_validation () =
  let check name =
    with_temp_dir (fun directory ->
        let id = "recovery-env" in
        let store = Store.jsonl ~session_dir:directory in
        let _ = ok (store.create ~id ~cwd:"/tmp/work") in
        let responses = ref [] in
        let completions = ref 0 in
        let received_schemas = ref [] in
        let received_messages = ref [] in
        let model =
          injected_model_capability ~responses ~completions ~received_schemas
            ~received_messages
        in
        let tools =
          injected_tools_capability
            ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Error "unexpected tool execution")
        in
        with_env "BOILERPLATE_OUTPUT_LIMIT_RETRIES" (Some "6") (fun () ->
          with_env "BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES" (Some "0") (fun () ->
            with_env name (Some "-1") (fun () ->
              match
                Agent_loop.run_tools ~model ~store ~tools
                  ~provider_model:"injected/provider" ~models_path:"models.json"
                  ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
                  ~id ~prompt:"go" ~max_turns:3
              with
              | Error error ->
                assert (contains error (name ^ " must be a non-negative integer"));
                assert (!completions = 0)
              | Ok _ -> failwith ("invalid " ^ name ^ " was accepted")))))
  in
  check "BOILERPLATE_OUTPUT_LIMIT_RETRIES";
  check "BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES"

let test_usage_persists_per_call_cost_summary () =
  with_temp_dir (fun directory ->
      let id = "cost-summary" in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id ~cwd:"/tmp/work") in
      let call = { Model.argument_error = None; Model.id = "call-cost"; name = "injected"; arguments = `Assoc [] } in
      let cost : Model.cost =
        { input = 0.1; output = 0.2; cache_read = 0.03;
          cache_write = 0.04; total = 0.37 }
      in
      let usage cost =
        { Model.prompt_tokens = Some 10; completion_tokens = Some 2;
          total_tokens = Some 12; cached_prompt_tokens = None;
          cache_creation_tokens = None; cost }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [call];
              usage = usage (Some { calls = [Some cost] }); finish_reason = None };
            { Model.text = "done"; thinking = None; tool_calls = [];
              usage = usage None;
              finish_reason = None } ]
      in
      let model =
        injected_model_capability ~responses ~completions:(ref 0)
          ~received_schemas:(ref []) ~received_messages:(ref [])
      in
      let tools =
        injected_tools_capability
          ~execute_detailed:
            (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
              Ok
                ({ Tool.stdout = "tool done"; stderr = ""; exit_code = 0;
                   truncated = false },
                 None))
      in
      let run =
        ok
          (Agent_loop.run_tools ~model ~store ~tools
             ~provider_model:"injected/model" ~models_path:"models.json"
             ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ()) ~id
             ~prompt:"go" ~max_turns:5)
      in
      assert (run.Agent_loop.error = None);
      let session = ok (store.read ~id) in
      let entries =
        List.filter (fun entry -> entry.Session.kind = "usage") session.Session.entries
      in
      assert (List.length entries = 1);
      let usage_json =
        match Session.json (List.hd entries) with
        | `Assoc fields -> List.assoc "usage" fields
        | _ -> failwith "usage entry is not an object"
      in
      let decoded = Model.usage_of_json usage_json in
      let total, subtotal = Model.cost_totals decoded.Model.cost in
      assert (total = None);
      (match subtotal with
       | Some value -> assert (abs_float (value -. 0.37) < 0.0000001)
       | None -> failwith "known cost subtotal was lost");
      match decoded.Model.cost with
      | Some { calls = [Some _; None] } -> ()
      | _ -> failwith "per-call cost entries were not preserved")

let test_agent_loop_repeat_read_uses_visible_body () =
  with_temp_dir (fun directory ->
      with_auto_compact_env "false" "85" "1" (fun () ->
        let id = "agent-repeat-read" in
        let store = Store.jsonl ~session_dir:directory in
        let _ = ok (store.create ~id ~cwd:"/tmp/work") in
        let workspace = Filename.concat directory (id ^ ".workspace") in
        write_text (Filename.concat workspace "note.txt") "body\n";
        let sandbox = Filename.concat directory "sandbox.sh" in
        write_text sandbox
          "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\" || exit 1\nexec \"$@\"\n";
        Unix.chmod sandbox 0o755;
        with_env "BOILERPLATE_SANDBOX" (Some sandbox) (fun () ->
          with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let read_call id =
              { Model.argument_error = None; Model.id = id; name = "read_file";
                arguments = `Assoc ["path", `String "note.txt"] }
            in
            let response text tool_calls =
              { Model.text = text; thinking = None; tool_calls;
                usage = Model.empty_usage; finish_reason = None }
            in
            let responses =
              ref
                [ response "" [read_call "read-1"];
                  response "" [read_call "read-2"]; response "done" [] ]
            in
            let completions = ref 0 in
            let received_schemas = ref [] in
            let received_messages = ref [] in
            let model =
              injected_model_capability ~responses ~completions
                ~received_schemas ~received_messages
            in
            let tools =
              compact_tools_capability
                ~execute_detailed:Tools.execute_with_models_detailed_with_store
            in
            let run =
              ok
                (Agent_loop.run_tools_with_system_prompt_and_metadata
                   ~system_prompt:"" ~metadata:None ~model ~store ~tools
                   ~provider_model:"" ~models_path:"" ~on_text_delta:(fun _ -> ())
                   ~on_tool_result:(fun _ -> ()) ~id ~prompt:"go" ~max_turns:5)
            in
            assert (run.Agent_loop.error = None);
            let messages = List.hd !received_messages in
            let first =
              List.find
                (fun message -> message.Context.tool_call_id = Some "read-1")
                (tool_messages messages)
            in
            let second =
              List.find
                (fun message -> message.Context.tool_call_id = Some "read-2")
                (tool_messages messages)
            in
            assert (test_message_text first = "body\n");
            assert (contains (test_message_text second) "already in context")))))

let () =
  test_compact_old_tool_results_preserves_metadata_and_recent_turns ();
  test_compact_old_tool_results_with_short_history ();
  test_compact_old_tool_results_clips_multibyte_summary ();
  test_agent_loop_compacts_old_tool_results_only_for_model ();
  test_agent_loop_repeat_read_uses_visible_body ();
  test_tool_recovery_env_validation ();
  test_output_limit_retries_discard_tool_call ();
  test_output_limit_feedback_variants ();
  test_output_limit_retries_are_bounded ();
  test_text_tool_call_recovery ();
  test_text_tool_call_code_blocks_do_not_retry ();
  test_text_tool_call_retries_are_bounded ();
  test_mixed_response_strips_text_markup ();
  test_repeated_identical_tool_failures_stop ();
  test_different_tool_failures_and_success_reset_guard ();
  test_state_tool_uses_effective_metadata ();
  test_usage_persists_per_call_cost_summary ();
  test_run_chat_success ();
  test_run_chat_system_prompt_is_first_and_not_durable ();
  test_run_chat_system_prompt_replaces_persisted_system ();
  test_run_chat_empty_prompt_filters_persisted_system ();
  test_run_tools_system_prompt_is_first_on_every_turn ();
  test_tool_result_summary_is_persisted_for_replay ();
  test_offloaded_skill_list_summary_uses_full_catalogue ();
  test_run_tools_empty_prompt_filters_persisted_system ();
  test_run_tools_system_prompt_metadata_replaces_persisted_system ();
  test_run_tools_injected_capabilities_success ();
  test_run_tools_tool_error_allows_retry ();
  test_run_tools_malformed_arguments_allow_sibling_and_retry ();
  test_run_tools_reports_usage_append_failure ();
  test_run_chat_metadata_usage_append_failure ();
  test_run_tools_max_turns_guard ();
  test_replay_summary_does_not_change_token_estimate ();
  test_tool_result_summary_arguments ();
  test_tool_result_summary_status_and_safety ();
  test_tool_result_summary_elapsed_format ();
  test_tool_result_summary_excludes_elapsed_for_non_timeout_tools ();
  test_tool_call_summary ();
  test_tool_call_start_callback ();
  test_auto_compact_chat_at_threshold ();
  test_auto_compact_chat_below_threshold ();
  test_auto_compact_default_max_tokens_zero_uses_percent ();
  test_auto_compact_positive_max_tokens_caps_threshold ();
  test_auto_compact_max_tokens_zero_disables_cap ();
  test_auto_compact_max_tokens_invalid ();
  test_auto_compact_chat_disabled ();
  test_auto_compact_chat_without_context_window ();
  test_auto_compact_chat_includes_system_prompt ();
  test_auto_compact_chat_keep_zero ();
  test_auto_compact_env_validation ();
  test_auto_compact_uses_provider_prompt_tokens ();
  test_auto_compact_usage_fallback_requires_single_call ();
  test_auto_compact_store_nothing_is_noop ();
  test_auto_compact_ignores_thinking_for_estimate_and_summary ();
  test_compaction_uses_model_summary ();
  test_compaction_empty_model_summary_counts_usage ();
  test_tool_run_compaction_uses_model_summary ();
  test_output_limit_retry_preserves_provider_prompt_tokens ();
  test_auto_compact_tool_run_has_one_attempt ();
  test_manual_compaction_consumes_auto_attempt ();
  test_compact_context_runs_after_current_appends ();
  test_compact_context_duplicate_ids_rejected_before_execution ();
  test_compact_context_batch_order_is_preserved ();
  test_model_compact_context_tool ();
  test_model_compact_context_rejects_invalid_keep_counts ();
  test_model_compact_context_failure_allows_retry ();
  test_model_compact_context_store_failure_is_fatal ();
  test_steering_after_tool_results ();
  test_steering_after_no_tool_response ();
  test_follow_up_waits_for_tool_work ();
  test_final_turn_with_steering_reports_max_turns ();
  test_final_turn_without_steering_succeeds ();
  print_endline "test_agent_loop: ok"
