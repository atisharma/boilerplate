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
  print_endline "test_store: ok"
