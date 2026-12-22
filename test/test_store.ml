module Store = Ocaml_agent.Store
module View = Ocaml_agent.View
module Session = Ocaml_agent.Session
module Context = Ocaml_agent.Context

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if Sys.is_directory path then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-store" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let read_bytes path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let contains text fragment =
  let fragment_length = String.length fragment in
  let rec loop index =
    index + fragment_length <= String.length text
    && (String.sub text index fragment_length = fragment || loop (index + 1))
  in
  loop 0

let error_message = function
  | Error error -> error
  | Ok _ -> failwith "expected Store error"

let without_provenance text =
  String.split_on_char '\n' text
  |> List.filter (fun line ->
       not (String.starts_with ~prefix:"<!-- entry " line))
  |> String.concat "\n"

let assert_projection_parity legacy_dir id (capability : Store.capability) =
  let legacy = ok (Store.read ~session_dir:legacy_dir ~id) in
  let via_capability = ok (capability.read ~id) in
  assert (ok (Context.messages legacy) = ok (Context.messages via_capability));
  assert (without_provenance (ok (View.render_markdown legacy))
          = without_provenance (ok (View.render_markdown via_capability)));
  assert (without_provenance (ok (View.render_context legacy))
          = without_provenance (ok (View.render_context via_capability)))

let make_capability_pair directory =
  let legacy_dir = Filename.concat directory "legacy" in
  let capability_dir = Filename.concat directory "capability" in
  let capability : Store.capability = Store.jsonl ~session_dir:capability_dir in
  let _ = ok (Store.create ~session_dir:legacy_dir ~id:"demo" ~cwd:"/tmp/work") in
  let _ = ok (capability.create ~id:"demo" ~cwd:"/tmp/work") in
  legacy_dir, capability_dir, capability

let assert_error_parity legacy_result capability_result =
  assert (error_message legacy_result = error_message capability_result)

let test_create_append_and_view () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let _entry_id = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"hello world") in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let markdown = ok (View.render_markdown session) in
      assert (contains markdown "hello world");
      assert (contains markdown "## user");
      assert (String.length (read_bytes path) > 0))

let test_fork_preserves_source () =
  with_temp_dir (fun directory ->
      let source_path = ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work") in
      let first_id = ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"first") in
      let _second_id = ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"second") in
      let before = read_bytes source_path in
      let fork_path = ok (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:first_id ~new_id:"fork") in
      assert (read_bytes source_path = before);
      let fork = ok (Store.read ~session_dir:directory ~id:"fork") in
      assert (List.length (ok (Ocaml_agent.Session.active_path fork)) = 1);
      let _ = ok (Store.append_message ~session_dir:directory ~id:"fork" ~role:"user" ~text:"fork only") in
      assert (read_bytes source_path = before);
      assert (String.length (read_bytes fork_path) > String.length before))

let test_import_pi_preserves_input () =
  with_temp_dir (fun directory ->
      let pi_dir = Filename.concat directory "pi" in
      let imported_dir = Filename.concat directory "imported" in
      let source_path = ok (Store.create ~session_dir:pi_dir ~id:"pi" ~cwd:"/tmp/pi-work") in
      let _ = ok (Store.append_message ~session_dir:pi_dir ~id:"pi" ~role:"user" ~text:"from pi") in
      let before = read_bytes source_path in
      let _ = ok (Store.import_pi ~session_dir:imported_dir ~source_path ~new_id:"imported") in
      assert (read_bytes source_path = before);
      let imported = ok (Store.read ~session_dir:imported_dir ~id:"imported") in
      let markdown = ok (View.render_markdown imported) in
      assert (contains markdown "from pi"))

let expect_store_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let write_version_one_session path id =
  let channel = open_out_bin path in
  output_string channel
    ("{\"type\":\"session\",\"version\":1,\"id\":\"" ^ id ^ "\","
     ^ "\"timestamp\":\"2026-01-01T00:00:00Z\",\"cwd\":\"/tmp/work\"}\n"
     ^ "{\"type\":\"message\",\"id\":\"a\",\"parentId\":null,"
     ^ "\"timestamp\":\"2026-01-01T00:00:00Z\",\"message\":{\"role\":\"user\",\"content\":\"hi\",\"timestamp\":0}}\n");
  close_out channel

let test_fork_error_paths () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work") in
      let first_id =
        ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user"
              ~text:"first")
      in
      expect_store_error "invalid source session id ../bad"
        (Store.fork ~session_dir:directory ~source_id:"../bad" ~entry_id:first_id
           ~new_id:"fork");
      expect_store_error "invalid new session id ../bad"
        (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:first_id
           ~new_id:"../bad");
      expect_store_error "entry missing not found"
        (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:"missing"
           ~new_id:"fork");
      expect_store_error "File exists"
        (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:first_id
           ~new_id:"source");
      let _ = ok (Store.create ~session_dir:directory ~id:"v1" ~cwd:"/tmp/work") in
      write_version_one_session (Store.session_path directory "v1") "v1";
      expect_store_error "forking version 1 sessions is not supported yet"
        (Store.fork ~session_dir:directory ~source_id:"v1" ~entry_id:"a"
           ~new_id:"fork-v1"))

let test_import_pi_error_paths () =
  with_temp_dir (fun directory ->
      let pi_dir = Filename.concat directory "pi" in
      let imported_dir = Filename.concat directory "imported" in
      let source_path = ok (Store.create ~session_dir:pi_dir ~id:"pi" ~cwd:"/tmp/pi-work") in
      expect_store_error "invalid new session id ../bad"
        (Store.import_pi ~session_dir:imported_dir ~source_path ~new_id:"../bad");
      expect_store_error (Unix.error_message Unix.ENOENT)
        (Store.import_pi ~session_dir:imported_dir
           ~source_path:(Filename.concat directory "missing.jsonl") ~new_id:"imported");
      expect_store_error "refusing to overwrite the pi input"
        (Store.import_pi ~session_dir:pi_dir ~source_path ~new_id:"pi");
      let _ = ok (Store.create ~session_dir:imported_dir ~id:"imported" ~cwd:"/tmp/work") in
      expect_store_error "File exists"
        (Store.import_pi ~session_dir:imported_dir ~source_path ~new_id:"imported");
      let v1_path = Filename.concat pi_dir "v1.jsonl" in
      write_version_one_session v1_path "v1";
      expect_store_error "importing version 1 sessions is not supported yet"
        (Store.import_pi ~session_dir:imported_dir ~source_path:v1_path ~new_id:"imported-v1"))

let test_append_validation () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let first_id =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"first")
      in
      expect_store_error "compaction target is empty"
        (Store.compact ~session_dir:directory ~id:"demo" ~first_kept_entry_id:""
           ~summary:"summary");
      expect_store_error "compaction summary is empty"
        (Store.compact ~session_dir:directory ~id:"demo"
           ~first_kept_entry_id:first_id ~summary:"");
      expect_store_error "compaction target missing is not on the active path"
        (Store.compact ~session_dir:directory ~id:"demo" ~first_kept_entry_id:"missing"
           ~summary:"summary");
      expect_store_error "rollback target is empty"
        (Store.rollback ~session_dir:directory ~id:"demo" ~target_id:"");
      expect_store_error "rollback target missing is not on the active path"
        (Store.rollback ~session_dir:directory ~id:"demo" ~target_id:"missing");
      expect_store_error "tool call id and name must be non-empty"
        (Store.append_tool_call ~session_dir:directory ~id:"demo" ~text:""
           ~calls:["", "shell", `Assoc []]);
      expect_store_error "duplicate tool call id c1"
        (Store.append_tool_call ~session_dir:directory ~id:"demo" ~text:""
           ~calls:["c1", "shell", `Assoc []; "c1", "shell", `Assoc []]);
      expect_store_error "tool result id and name must be non-empty"
        (Store.append_tool_result ~session_dir:directory ~id:"demo" ~tool_call_id:""
           ~tool_name:"shell" ~text:"out" ~is_error:false);
      expect_store_error "tool result id and name must be non-empty"
        (Store.append_tool_result ~session_dir:directory ~id:"demo" ~tool_call_id:"c1"
           ~tool_name:"" ~text:"out" ~is_error:false))

let test_invalid_role_is_rejected () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let before = read_bytes path in
      match Store.append_message ~session_dir:directory ~id:"demo" ~role:"invalid" ~text:"text" with
      | Error _ -> assert (read_bytes path = before)
      | Ok _ -> failwith "invalid role was accepted")

let test_rollback_preserves_history_and_restores_parent () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let first_id = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"first") in
      let second_id = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"second") in
      let _ = ok (Store.rollback ~session_dir:directory ~id:"demo" ~target_id:first_id) in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let active = ok (Session.active_path session) in
      assert (List.length active = 1);
      assert ((List.hd active).Session.id = Some first_id);
      assert (List.exists (fun entry -> entry.Session.id = Some second_id) session.Session.entries);
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"after rollback") in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let active = ok (Session.active_path session) in
      assert (List.length active = 2);
      assert (List.length session.Session.entries = 4))

let test_compaction_appends_checkpoint () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let first_id = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"first") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"second") in
      let _ = ok (Store.compact ~session_dir:directory ~id:"demo" ~first_kept_entry_id:first_id ~summary:"checkpoint") in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      assert (List.length session.Session.entries = 3);
      let active = ok (Session.active_path session) in
      assert (List.length active = 3);
      let markdown = ok (View.render_markdown session) in
      assert (contains markdown "Compaction");
      assert (contains markdown "checkpoint"))

let test_compact_auto_reduces_context () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"first") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"assistant" ~text:"answer one") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"second") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"assistant" ~text:"answer two") in
      let third_id = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"third") in
      let before = ok (Store.read ~session_dir:directory ~id:"demo") in
      let before_context = ok (Session.context_entries before) in
      let _ = ok (Store.compact_auto ~session_dir:directory ~id:"demo" ~keep_user_turns:1) in
      let after = ok (Store.read ~session_dir:directory ~id:"demo") in
      assert (List.length after.Session.entries = List.length before.Session.entries + 1);
      let context = ok (Session.context_entries after) in
      assert (List.length context < List.length before_context);
      assert (List.length context = 2);
      assert ((List.hd context).Session.kind = "compaction");
      assert ((List.hd (List.tl context)).Session.id = Some third_id);
      let markdown = ok (View.render_context after) in
      assert (contains markdown "Compaction");
      assert (contains markdown "[User Messages]");
      let messages = ok (Context.messages after) in
      assert (List.length messages = 2);
      let first = List.hd messages in
      assert (first.Context.role = "user");
      assert (contains (Yojson.Basic.to_string first.Context.content) "compacted into"))

let test_compact_auto_rejects_short_session () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"only") in
      let before = read_bytes path in
      match Store.compact_auto ~session_dir:directory ~id:"demo" ~keep_user_turns:1 with
      | Error _ -> assert (read_bytes path = before)
      | Ok _ -> failwith "short session was compacted")

let test_compact_auto_keep_all_is_noop () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"first") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"assistant" ~text:"answer") in
      let _ = ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user" ~text:"second") in
      let before = read_bytes path in
      match Store.compact_auto ~session_dir:directory ~id:"demo" ~keep_user_turns:2 with
      | Error _ -> assert (read_bytes path = before)
      | Ok _ -> failwith "keep-all compaction discarded the tail")

let test_tool_result_details () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let _ =
        ok
          (Store.append_tool_call ~session_dir:directory ~id:"demo" ~text:"search"
             ~calls:["call", "web_search", `Assoc []])
      in
      let details = `Assoc ["responseId", `String "abc"] in
      let _ =
        ok
          (Store.append_tool_result_with_details_unlocked ~session_dir:directory ~id:"demo"
             ~tool_call_id:"call" ~tool_name:"web_search" ~text:"result" ~is_error:false
             ~details:(Some details))
      in
      let raw = read_bytes path in
      assert (contains raw "\"details\"");
      assert (contains raw "\"responseId\":\"abc\"");
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      match
        List.find_opt (fun message -> message.Context.role = "toolResult") messages
      with
      | Some message -> (
        match message.Context.details with
        | Some details ->
          assert (Yojson.Basic.to_string details = "{\"responseId\":\"abc\"}")
        | None -> failwith "tool result details were not parsed")
      | None -> failwith "tool result message was not found")

let test_header_id_mismatch_is_rejected () =
  (* A session file whose header id differs from the requested id must be
     rejected by read and by appends, not silently accepted. *)
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"mine" ~cwd:"/tmp/work") in
      let path = Store.session_path directory "mine" in
      let channel = open_out_bin path in
      output_string channel
        ("{\"type\":\"session\",\"version\":3,\"id\":\"other\","
         ^ "\"timestamp\":\"2026-12-21T00:00:00.000Z\",\"cwd\":\"/tmp/work\"}\n");
      close_out channel;
      let expect_mismatch = function
        | Error error ->
          assert (contains error "session header id other does not match requested id mine")
        | Ok _ -> failwith "a mismatched header id was accepted"
      in
      expect_mismatch (Store.read ~session_dir:directory ~id:"mine");
      expect_mismatch
        (Store.append_message ~session_dir:directory ~id:"mine" ~role:"user" ~text:"hi");
      expect_mismatch
        (Store.append_turn ~session_dir:directory ~id:"mine" ~prompt:"p" ~reply:"r"))

let test_jsonl_constructor_is_pure () =
  with_temp_dir (fun directory ->
      let session_dir = Filename.concat directory "missing" in
      let capability : Store.capability = Store.jsonl ~session_dir in
      assert (capability.session_dir = session_dir);
      assert (not (Sys.file_exists session_dir));
      assert (capability.session_path "../bad" =
              Filename.concat session_dir "../bad.jsonl");
      assert (capability.workspace_path "demo" =
              Filename.concat session_dir "demo.workspace"))

let test_capability_projection_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      let _ =
        ok
          (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role:"user"
             ~text:"first")
      in
      let _ = ok (capability.append_message ~id:"demo" ~role:"user" ~text:"first") in
      let _ =
        ok
          (Store.append_turn ~session_dir:legacy_dir ~id:"demo" ~prompt:"prompt"
             ~reply:"reply")
      in
      let _ = ok (capability.append_turn ~id:"demo" ~prompt:"prompt" ~reply:"reply") in
      let calls = ["call", "web_search", `Assoc []] in
      let _ =
        ok
          (Store.append_tool_call ~session_dir:legacy_dir ~id:"demo" ~text:"search"
             ~calls)
      in
      let _ = ok (capability.append_tool_call ~id:"demo" ~text:"search" ~calls) in
      let _ =
        ok
          (Store.append_tool_result ~session_dir:legacy_dir ~id:"demo"
             ~tool_call_id:"call" ~tool_name:"web_search" ~text:"result" ~is_error:false)
      in
      let _ =
        ok
          (capability.append_tool_result ~id:"demo" ~tool_call_id:"call"
             ~tool_name:"web_search" ~text:"result" ~is_error:false)
      in
      let details = `Assoc ["responseId", `String "abc"] in
      let _ =
        ok
          (Store.append_tool_result_with_details ~session_dir:legacy_dir ~id:"demo"
             ~tool_call_id:"call" ~tool_name:"web_search" ~text:"detailed"
             ~is_error:false ~details:(Some details))
      in
      let _ =
        ok
          (capability.append_tool_result_with_details ~id:"demo" ~tool_call_id:"call"
             ~tool_name:"web_search" ~text:"detailed" ~is_error:false
             ~details:(Some details))
      in
      assert_projection_parity legacy_dir "demo" capability)

let test_capability_run_lock_and_unlocked_operations () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      let direct_called = ref false in
      assert
        (capability.with_run_lock ~id:"demo" (fun () ->
             direct_called := true;
             Ok ())
         = Ok ());
      assert !direct_called;
      let legacy_message =
        ok
          (Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
               Store.append_message_unlocked ~session_dir:legacy_dir ~id:"demo"
                 ~role:"user" ~text:"unlocked question"))
      in
      let capability_message =
        ok
          (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
               capability.append_message_unlocked ~id:"demo" ~role:"user"
                 ~text:"unlocked question"))
      in
      assert (String.length legacy_message > 0);
      assert (String.length capability_message > 0);
      let _ =
        ok
          (Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
               Store.append_turn_unlocked ~session_dir:legacy_dir ~id:"demo"
                 ~prompt:"unlocked prompt" ~reply:"unlocked reply"))
      in
      let _ =
        ok
          (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
               capability.append_turn_unlocked ~id:"demo" ~prompt:"unlocked prompt"
                 ~reply:"unlocked reply"))
      in
      let calls = ["unlocked-call", "shell", `Assoc []] in
      let _ =
        ok
          (Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
               Store.append_tool_call_unlocked ~session_dir:legacy_dir ~id:"demo"
                 ~text:"unlocked call" ~calls))
      in
      let _ =
        ok
          (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
               capability.append_tool_call_unlocked ~id:"demo" ~text:"unlocked call"
                 ~calls))
      in
      let _ =
        ok
          (Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
               Store.append_tool_result_unlocked ~session_dir:legacy_dir ~id:"demo"
                 ~tool_call_id:"unlocked-call" ~tool_name:"shell" ~text:"out"
                 ~is_error:false))
      in
      let _ =
        ok
          (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
               capability.append_tool_result_unlocked ~id:"demo"
                 ~tool_call_id:"unlocked-call" ~tool_name:"shell" ~text:"out"
                 ~is_error:false))
      in
      let details = `Assoc ["responseId", `String "unlocked"] in
      let _ =
        ok
          (Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
               Store.append_tool_result_with_details_unlocked
                 ~session_dir:legacy_dir ~id:"demo" ~tool_call_id:"unlocked-call"
                 ~tool_name:"shell" ~text:"detailed out" ~is_error:false
                 ~details:(Some details)))
      in
      let _ =
        ok
          (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
               capability.append_tool_result_with_details_unlocked ~id:"demo"
                 ~tool_call_id:"unlocked-call" ~tool_name:"shell"
                 ~text:"detailed out" ~is_error:false ~details:(Some details)))
      in
      let legacy_error =
        Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
            (Error "callback failed" : (unit, string) result))
      in
      let capability_error =
        Store.with_capability_run_lock capability ~id:"demo" (fun () ->
            (Error "callback failed" : (unit, string) result))
      in
      assert_error_parity legacy_error capability_error;
      assert (error_message legacy_error = "callback failed");
      assert
        (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
             Ok "reacquired")
         = Ok "reacquired");
      assert (Sys.file_exists (Store.session_path legacy_dir "demo" ^ ".lock"));
      assert (Sys.file_exists (capability.session_path "demo" ^ ".lock"));
      assert_projection_parity legacy_dir "demo" capability)

let test_capability_compact_rollback_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      let legacy_first =
        ok
          (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role:"user"
             ~text:"first")
      in
      let capability_first =
        ok (capability.append_message ~id:"demo" ~role:"user" ~text:"first")
      in
      let _ =
        ok
          (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role:"user"
             ~text:"second")
      in
      let _ = ok (capability.append_message ~id:"demo" ~role:"user" ~text:"second") in
      let _ =
        ok
          (Store.compact ~session_dir:legacy_dir ~id:"demo"
             ~first_kept_entry_id:legacy_first ~summary:"checkpoint")
      in
      let _ =
        ok
          (capability.compact ~id:"demo" ~first_kept_entry_id:capability_first
             ~summary:"checkpoint")
      in
      let _ =
        ok (Store.rollback ~session_dir:legacy_dir ~id:"demo" ~target_id:legacy_first)
      in
      let _ = ok (capability.rollback ~id:"demo" ~target_id:capability_first) in
      let legacy = ok (Store.read ~session_dir:legacy_dir ~id:"demo") in
      let via_capability = ok (capability.read ~id:"demo") in
      assert (List.length legacy.Session.entries = List.length via_capability.Session.entries);
      assert (List.length (ok (Session.active_path legacy)) = 1);
      assert (List.length (ok (Session.active_path via_capability)) = 1);
      assert_projection_parity legacy_dir "demo" capability)

let test_capability_compact_auto_context_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      let messages =
        ["user", "first"; "assistant", "answer one"; "user", "second";
         "assistant", "answer two"; "user", "third"]
      in
      List.iter
        (fun (role, text) ->
          let _ =
            ok
              (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role ~text)
          in
          let _ = ok (capability.append_message ~id:"demo" ~role ~text) in
          ())
        messages;
      let before = ok (capability.read ~id:"demo") in
      let before_context = ok (Session.context_entries before) in
      let _ = ok (Store.compact_auto ~session_dir:legacy_dir ~id:"demo" ~keep_user_turns:1) in
      let _ = ok (capability.compact_auto ~id:"demo" ~keep_user_turns:1) in
      let legacy_after = ok (Store.read ~session_dir:legacy_dir ~id:"demo") in
      let after = ok (capability.read ~id:"demo") in
      let context = ok (Session.context_entries after) in
      assert (List.length legacy_after.Session.entries = List.length after.Session.entries);
      assert (List.length context < List.length before_context);
      assert (List.length context = 2);
      assert_projection_parity legacy_dir "demo" capability)

let test_capability_fork_import_source_preservation () =
  with_temp_dir (fun directory ->
      let legacy_dir = Filename.concat directory "legacy" in
      let capability_dir = Filename.concat directory "capability" in
      let capability : Store.capability = Store.jsonl ~session_dir:capability_dir in
      let legacy_source =
        ok (Store.create ~session_dir:legacy_dir ~id:"source" ~cwd:"/tmp/work")
      in
      let capability_source = ok (capability.create ~id:"source" ~cwd:"/tmp/work") in
      let legacy_first =
        ok
          (Store.append_message ~session_dir:legacy_dir ~id:"source" ~role:"user"
             ~text:"first")
      in
      let capability_first =
        ok (capability.append_message ~id:"source" ~role:"user" ~text:"first")
      in
      let _ =
        ok
          (Store.append_message ~session_dir:legacy_dir ~id:"source" ~role:"user"
             ~text:"second")
      in
      let _ = ok (capability.append_message ~id:"source" ~role:"user" ~text:"second") in
      let legacy_before = read_bytes legacy_source in
      let capability_before = read_bytes capability_source in
      let _ =
        ok
          (Store.fork ~session_dir:legacy_dir ~source_id:"source"
             ~entry_id:legacy_first ~new_id:"fork")
      in
      let _ =
        ok
          (capability.fork ~source_id:"source" ~entry_id:capability_first ~new_id:"fork")
      in
      assert (read_bytes legacy_source = legacy_before);
      assert (read_bytes capability_source = capability_before);
      let legacy_fork = ok (Store.read ~session_dir:legacy_dir ~id:"fork") in
      let capability_fork = ok (capability.read ~id:"fork") in
      assert (List.length legacy_fork.Session.entries = 1);
      assert (List.length capability_fork.Session.entries = 1);
      let _ =
        ok (Store.append_message ~session_dir:legacy_dir ~id:"fork" ~role:"user" ~text:"after")
      in
      let _ = ok (capability.append_message ~id:"fork" ~role:"user" ~text:"after") in
      assert (read_bytes legacy_source = legacy_before);
      assert (read_bytes capability_source = capability_before);
      assert_projection_parity legacy_dir "fork" capability;
      let legacy_pi_dir = Filename.concat directory "legacy-pi" in
      let capability_pi_dir = Filename.concat directory "capability-pi" in
      let pi_capability : Store.capability = Store.jsonl ~session_dir:capability_pi_dir in
      let legacy_pi =
        ok (Store.create ~session_dir:legacy_pi_dir ~id:"pi" ~cwd:"/tmp/pi-work")
      in
      let capability_pi = ok (pi_capability.create ~id:"pi" ~cwd:"/tmp/pi-work") in
      let _ =
        ok
          (Store.append_message ~session_dir:legacy_pi_dir ~id:"pi" ~role:"user"
             ~text:"from pi")
      in
      let _ =
        ok (pi_capability.append_message ~id:"pi" ~role:"user" ~text:"from pi")
      in
      let _ =
        ok
          (Store.append_message ~session_dir:legacy_pi_dir ~id:"pi" ~role:"assistant"
             ~text:"answer")
      in
      let _ = ok (pi_capability.append_message ~id:"pi" ~role:"assistant" ~text:"answer") in
      let legacy_pi_before = read_bytes legacy_pi in
      let capability_pi_before = read_bytes capability_pi in
      let _ =
        ok
          (Store.import_pi ~session_dir:legacy_dir ~source_path:legacy_pi
             ~new_id:"imported")
      in
      let _ =
        ok (capability.import_pi ~source_path:capability_pi ~new_id:"imported")
      in
      assert (read_bytes legacy_pi = legacy_pi_before);
      assert (read_bytes capability_pi = capability_pi_before);
      let _ =
        ok
          (Store.append_message ~session_dir:legacy_dir ~id:"imported" ~role:"user"
             ~text:"after import")
      in
      let _ =
        ok (capability.append_message ~id:"imported" ~role:"user" ~text:"after import")
      in
      assert (read_bytes legacy_pi = legacy_pi_before);
      assert (read_bytes capability_pi = capability_pi_before);
      assert_projection_parity legacy_dir "imported" capability)

let test_capability_validation_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      assert_error_parity
        (Store.create ~session_dir:legacy_dir ~id:"../bad" ~cwd:"/tmp/work")
        (capability.create ~id:"../bad" ~cwd:"/tmp/work");
      assert_error_parity
        (Store.read ~session_dir:legacy_dir ~id:"../bad")
        (capability.read ~id:"../bad");
      assert_error_parity
        (Store.with_run_lock ~session_dir:legacy_dir ~id:"../bad" (fun () -> Ok ()))
        (Store.with_capability_run_lock capability ~id:"../bad" (fun () -> Ok ()));
      assert_error_parity
        (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role:"invalid"
           ~text:"text")
        (capability.append_message ~id:"demo" ~role:"invalid" ~text:"text");
      assert_error_parity
        (Store.append_message_unlocked ~session_dir:legacy_dir ~id:"demo"
           ~role:"invalid" ~text:"text")
        (capability.append_message_unlocked ~id:"demo" ~role:"invalid" ~text:"text");
      assert_error_parity
        (Store.append_turn ~session_dir:legacy_dir ~id:"../bad" ~prompt:"p" ~reply:"r")
        (capability.append_turn ~id:"../bad" ~prompt:"p" ~reply:"r");
      assert_error_parity
        (Store.compact ~session_dir:legacy_dir ~id:"demo" ~first_kept_entry_id:""
           ~summary:"summary")
        (capability.compact ~id:"demo" ~first_kept_entry_id:"" ~summary:"summary");
      assert_error_parity
        (Store.compact ~session_dir:legacy_dir ~id:"demo"
           ~first_kept_entry_id:"missing" ~summary:"summary")
        (capability.compact ~id:"demo" ~first_kept_entry_id:"missing"
           ~summary:"summary");
      assert_error_parity
        (Store.rollback ~session_dir:legacy_dir ~id:"demo" ~target_id:"")
        (capability.rollback ~id:"demo" ~target_id:"");
      assert_error_parity
        (Store.rollback ~session_dir:legacy_dir ~id:"demo" ~target_id:"missing")
        (capability.rollback ~id:"demo" ~target_id:"missing");
      assert_error_parity
        (Store.append_tool_call ~session_dir:legacy_dir ~id:"demo" ~text:""
           ~calls:["", "shell", `Assoc []])
        (capability.append_tool_call ~id:"demo" ~text:""
           ~calls:["", "shell", `Assoc []]);
      assert_error_parity
        (Store.append_tool_call ~session_dir:legacy_dir ~id:"demo" ~text:""
           ~calls:["c1", "shell", `Assoc []; "c1", "shell", `Assoc []])
        (capability.append_tool_call ~id:"demo" ~text:""
           ~calls:["c1", "shell", `Assoc []; "c1", "shell", `Assoc []]);
      assert_error_parity
        (Store.append_tool_result ~session_dir:legacy_dir ~id:"demo"
           ~tool_call_id:"c1" ~tool_name:"" ~text:"out" ~is_error:false)
        (capability.append_tool_result ~id:"demo" ~tool_call_id:"c1" ~tool_name:""
           ~text:"out" ~is_error:false);
      assert_error_parity
        (Store.append_tool_result_with_details ~session_dir:legacy_dir ~id:"demo"
           ~tool_call_id:"" ~tool_name:"shell" ~text:"out" ~is_error:false
           ~details:None)
        (capability.append_tool_result_with_details ~id:"demo" ~tool_call_id:""
           ~tool_name:"shell" ~text:"out" ~is_error:false ~details:None);
      assert_error_parity
        (Store.compact_auto ~session_dir:legacy_dir ~id:"demo" ~keep_user_turns:1)
        (capability.compact_auto ~id:"demo" ~keep_user_turns:1);
      assert_error_parity
        (Store.fork ~session_dir:legacy_dir ~source_id:"../bad" ~entry_id:"missing"
           ~new_id:"fork")
        (capability.fork ~source_id:"../bad" ~entry_id:"missing" ~new_id:"fork");
      assert_error_parity
        (Store.fork ~session_dir:legacy_dir ~source_id:"demo" ~entry_id:"missing"
           ~new_id:"../bad")
        (capability.fork ~source_id:"demo" ~entry_id:"missing" ~new_id:"../bad");
      assert_error_parity
        (Store.import_pi ~session_dir:legacy_dir ~source_path:"missing" ~new_id:"../bad")
        (capability.import_pi ~source_path:"missing" ~new_id:"../bad"))

let test_unlocked_append_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      let legacy_id =
        ok
          (Store.append_message_unlocked ~session_dir:legacy_dir ~id:"demo"
             ~role:"user" ~text:"unlocked outside lock")
      in
      let capability_id =
        ok
          (capability.append_message_unlocked ~id:"demo" ~role:"user"
             ~text:"unlocked outside lock")
      in
      assert (String.length legacy_id > 0);
      assert (String.length capability_id > 0);
      assert (not (Sys.file_exists (Store.session_path legacy_dir "demo" ^ ".lock")));
      assert (not (Sys.file_exists (capability.session_path "demo" ^ ".lock")));
      assert_projection_parity legacy_dir "demo" capability)

let test_context_edit_append_preserves_raw_history () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let target =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"original")
      in
      let before = read_bytes path in
      let edit =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo" ~target_id:target
             ~replacement:(`Assoc ["content", `String "edited"]))
      in
      assert (edit <> "");
      let after = read_bytes path in
      assert (String.starts_with ~prefix:before after);
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert (List.length messages = 1);
      let content = Yojson.Basic.to_string (List.hd messages).Context.content in
      assert (contains content "edited");
      assert (not (contains content "original"));
      assert (contains after "\"content\":\"original\"");
      let before_delete = read_bytes path in
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo" ~target_id:target
             ~replacement:`Null)
      in
      assert (String.starts_with ~prefix:before_delete (read_bytes path));
      let deleted = ok (Store.read ~session_dir:directory ~id:"demo") in
      assert (ok (Context.messages deleted) = []);
      assert (contains (read_bytes path) "\"content\":\"original\""))

let test_context_edit_last_edit_wins () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let target =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"original")
      in
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo" ~target_id:target
             ~replacement:(`Assoc ["content", `String "first"]))
      in
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo" ~target_id:target
             ~replacement:(`Assoc ["content", `String "second"]))
      in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert (List.length messages = 1);
      let content = Yojson.Basic.to_string (List.hd messages).Context.content in
      assert (contains content "second");
      assert (not (contains content "first"));
      assert (not (contains content "original")))

let test_context_edit_can_follow_deletion () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let target =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"original")
      in
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo" ~target_id:target
             ~replacement:`Null)
      in
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo" ~target_id:target
             ~replacement:(`Assoc ["content", `String "restored"]))
      in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert (List.length messages = 1);
      assert
        (contains
           (Yojson.Basic.to_string (List.hd messages).Context.content)
           "restored"))

let test_context_edit_and_custom_append_validation () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let target =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"original")
      in
      let branch =
        ok (Store.append_branch_summary ~session_dir:directory ~id:"demo" ~summary:"branch")
      in
      let expect_unchanged fragment f =
        let before = read_bytes path in
        expect_store_error fragment (f ());
        assert (read_bytes path = before)
      in
      expect_unchanged "does not exist in the selected context" (fun () ->
          Store.append_context_edit ~session_dir:directory ~id:"demo"
            ~target_id:"missing" ~replacement:`Null);
      expect_unchanged "context_edit replacement must be an object or null" (fun () ->
          Store.append_context_edit ~session_dir:directory ~id:"demo"
            ~target_id:target ~replacement:(`String "invalid"));
      expect_unchanged "context_edit replacement has no content" (fun () ->
          Store.append_context_edit ~session_dir:directory ~id:"demo"
            ~target_id:target ~replacement:(`Assoc []));
      expect_unchanged "context_edit target kind is not supported" (fun () ->
          Store.append_context_edit ~session_dir:directory ~id:"demo"
            ~target_id:branch ~replacement:`Null);
      expect_unchanged "branch summary is empty" (fun () ->
          Store.append_branch_summary ~session_dir:directory ~id:"demo" ~summary:"");
      let content = `Assoc ["nested", `List [`Int 1; `Bool true; `Null]] in
      let custom =
        ok (Store.append_custom_message ~session_dir:directory ~id:"demo" ~content)
      in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let entry =
        List.find (fun entry -> entry.Session.id = Some custom) session.Session.entries
      in
      assert (entry.Session.kind = "custom_message");
      (match Session.json entry with
       | `Assoc fields -> assert (List.assoc_opt "content" fields = Some content)
       | _ -> failwith "custom message is not an object"))

let test_context_edit_compaction_boundaries () =
  with_temp_dir (fun directory ->
      let retained_path =
        ok (Store.create ~session_dir:directory ~id:"retained" ~cwd:"/tmp/work")
      in
      let retained =
        ok (Store.append_message ~session_dir:directory ~id:"retained" ~role:"user"
              ~text:"retained")
      in
      let system =
        ok (Store.append_message ~session_dir:directory ~id:"retained" ~role:"system"
              ~text:"system")
      in
      let _ =
        ok (Store.append_message ~session_dir:directory ~id:"retained" ~role:"user"
              ~text:"tail")
      in
      let _ =
        ok
          (Store.compact ~session_dir:directory ~id:"retained"
             ~first_kept_entry_id:retained ~summary:"checkpoint")
      in
      let before = read_bytes retained_path in
      expect_store_error "does not exist in the selected context"
        (Store.append_context_edit ~session_dir:directory ~id:"retained"
           ~target_id:system ~replacement:`Null);
      assert (read_bytes retained_path = before);
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"retained"
             ~target_id:retained ~replacement:`Null)
      in
      let dropped_path =
        ok (Store.create ~session_dir:directory ~id:"dropped" ~cwd:"/tmp/work")
      in
      let dropped =
        ok (Store.append_message ~session_dir:directory ~id:"dropped" ~role:"user"
              ~text:"dropped")
      in
      let kept =
        ok (Store.append_message ~session_dir:directory ~id:"dropped" ~role:"user"
              ~text:"kept")
      in
      let _ =
        ok
          (Store.compact ~session_dir:directory ~id:"dropped"
             ~first_kept_entry_id:kept ~summary:"checkpoint")
      in
      let before = read_bytes dropped_path in
      expect_store_error "does not exist in the selected context"
        (Store.append_context_edit ~session_dir:directory ~id:"dropped"
           ~target_id:dropped ~replacement:`Null);
      assert (read_bytes dropped_path = before);
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"dropped"
             ~target_id:kept ~replacement:`Null)
      in
      ())

let test_context_edit_ignores_inactive_branch () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let target =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"original")
      in
      let inactive =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"inactive")
      in
      let _ = ok (Store.rollback ~session_dir:directory ~id:"demo" ~target_id:target) in
      let _ =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"branch")
      in
      let before = read_bytes path in
      expect_store_error "does not exist in the selected context"
        (Store.append_context_edit ~session_dir:directory ~id:"demo"
           ~target_id:inactive ~replacement:`Null);
      assert (read_bytes path = before);
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo"
             ~target_id:target
             ~replacement:(`Assoc ["content", `String "branch edit"]))
      in
      let _ = ok (Store.rollback ~session_dir:directory ~id:"demo" ~target_id:target) in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert (List.length messages = 1);
      let content = Yojson.Basic.to_string (List.hd messages).Context.content in
      assert (contains content "original");
      assert (not (contains content "branch edit"));
      assert (contains (read_bytes path) "branch edit"))

let test_capability_context_append_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      let legacy_target =
        ok (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role:"user"
              ~text:"original")
      in
      let capability_target =
        ok (capability.append_message ~id:"demo" ~role:"user" ~text:"original")
      in
      let replacement = `Assoc ["content", `String "edited"] in
      let _ =
        ok
          (Store.append_context_edit ~session_dir:legacy_dir ~id:"demo"
             ~target_id:legacy_target ~replacement)
      in
      let _ =
        ok (capability.append_context_edit ~id:"demo" ~target_id:capability_target ~replacement)
      in
      let _ =
        ok (Store.append_branch_summary ~session_dir:legacy_dir ~id:"demo" ~summary:"branch")
      in
      let _ = ok (capability.append_branch_summary ~id:"demo" ~summary:"branch") in
      let content = `Assoc ["value", `Int 1] in
      let _ =
        ok (Store.append_custom_message ~session_dir:legacy_dir ~id:"demo" ~content)
      in
      let _ = ok (capability.append_custom_message ~id:"demo" ~content) in
      assert_projection_parity legacy_dir "demo" capability;
      let legacy = ok (Store.read ~session_dir:legacy_dir ~id:"demo") in
      let via_capability = ok (capability.read ~id:"demo") in
      assert
        (List.map (fun entry -> entry.Session.kind) legacy.Session.entries
         = List.map (fun entry -> entry.Session.kind) via_capability.Session.entries);
      assert_error_parity
        (Store.append_context_edit ~session_dir:legacy_dir ~id:"demo"
           ~target_id:"missing" ~replacement:`Null)
        (capability.append_context_edit ~id:"demo" ~target_id:"missing" ~replacement:`Null);
      assert_error_parity
        (Store.append_branch_summary ~session_dir:legacy_dir ~id:"demo" ~summary:"")
        (capability.append_branch_summary ~id:"demo" ~summary:""))

let () =
  test_create_append_and_view ();
  test_fork_preserves_source ();
  test_import_pi_preserves_input ();
  test_invalid_role_is_rejected ();
  test_append_validation ();
  test_fork_error_paths ();
  test_import_pi_error_paths ();
  test_rollback_preserves_history_and_restores_parent ();
  test_compaction_appends_checkpoint ();
  test_compact_auto_reduces_context ();
  test_compact_auto_rejects_short_session ();
  test_compact_auto_keep_all_is_noop ();
  test_tool_result_details ();
  test_header_id_mismatch_is_rejected ();
  test_jsonl_constructor_is_pure ();
  test_capability_projection_parity ();
  test_capability_run_lock_and_unlocked_operations ();
  test_capability_compact_rollback_parity ();
  test_capability_compact_auto_context_parity ();
  test_capability_fork_import_source_preservation ();
  test_capability_validation_parity ();
  test_unlocked_append_parity ();
  test_context_edit_append_preserves_raw_history ();
  test_context_edit_last_edit_wins ();
  test_context_edit_can_follow_deletion ();
  test_context_edit_and_custom_append_validation ();
  test_context_edit_compaction_boundaries ();
  test_context_edit_ignores_inactive_branch ();
  test_capability_context_append_parity ();
  print_endline "test_store: ok"
