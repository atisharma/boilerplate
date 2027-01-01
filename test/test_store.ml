module Store = Boilerplate.Store
module View = Boilerplate.View
module Session = Boilerplate.Session
module Context = Boilerplate.Context
module Model = Boilerplate.Model
module Model_profile = Boilerplate.Model_profile
module Image = Boilerplate.Image

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if Sys.is_directory path then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-store" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let read_bytes path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let write_bytes path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let header_fields path =
  let channel = open_in_bin path in
  let line =
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> input_line channel)
  in
  match Yojson.Basic.from_string line with
  | `Assoc fields -> fields
  | _ -> failwith "session header is not an object"

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    f

let with_project_env directory read_only f =
  with_env "BOILERPLATE_PROJECT_DIR" (Some directory) (fun () ->
    with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some read_only) f)

let without_project_env f =
  with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
    with_env "BOILERPLATE_PROJECT_READ_ONLY" None f)

let assert_header_project path directory read_only =
  let fields = header_fields path in
  assert (List.assoc_opt "projectDir" fields = Some (`String directory));
  assert (List.assoc_opt "projectReadOnly" fields = Some (`Bool read_only))

let assert_header_project_absent path =
  let fields = header_fields path in
  assert (List.assoc_opt "projectDir" fields = None);
  assert (List.assoc_opt "projectReadOnly" fields = None)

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

(* Independently generated legacy and capability sessions assign different
   entry ids, so compaction summaries differ only in their
   [ (entry <id>) ] references. Replace each such reference with a fixed
   placeholder for projection-parity comparison; other text is unchanged. *)
let normalize_entry_references text =
  let prefix = " (entry " in
  let prefix_length = String.length prefix in
  let length = String.length text in
  let buffer = Buffer.create length in
  let rec scan index =
    if index >= length then ()
    else if
      index + prefix_length <= length
      && String.sub text index prefix_length = prefix
    then (
      match String.index_from_opt text (index + prefix_length) ')' with
      | Some close
        when close > index + prefix_length
             && not
                  (String.exists
                     (fun character ->
                       character = ' ' || character = '\t' || character = '\n'
                       || character = '\r')
                     (String.sub text (index + prefix_length)
                        (close - index - prefix_length))) ->
        Buffer.add_string buffer " (entry ID)";
        scan (close + 1)
      | _ ->
        Buffer.add_char buffer text.[index];
        scan (index + 1))
    else (
      Buffer.add_char buffer text.[index];
      scan (index + 1))
  in
  scan 0;
  Buffer.contents buffer

let normalize_json json =
  normalize_entry_references (Yojson.Basic.to_string json)

let normalize_context_message message =
  ( message.Context.role,
    normalize_json message.Context.content,
    message.Context.tool_call_id,
    message.Context.tool_name,
    List.map normalize_json message.Context.tool_calls,
    Option.map normalize_json message.Context.details,
    Option.map normalize_entry_references message.Context.thinking )

let test_normalize_entry_references () =
  assert (normalize_entry_references "hello (entry abc-123) world" = "hello (entry ID) world");
  assert
    (normalize_entry_references "(entry first) and (entry second)" = "(entry first) and (entry ID)");
  assert
    (normalize_entry_references "a (entry one) b (entry two) c" = "a (entry ID) b (entry ID) c");
  assert (normalize_entry_references "(entry at-start)" = "(entry at-start)");
  assert (normalize_entry_references "empty (entry )" = "empty (entry )");
  assert (normalize_entry_references "spaced (entry a b)" = "spaced (entry a b)");
  assert (normalize_entry_references "unclosed (entry abc" = "unclosed (entry abc")

let assert_projection_parity legacy_dir id (capability : Store.capability) =
  let legacy = ok (Store.read ~session_dir:legacy_dir ~id) in
  let via_capability = ok (capability.read ~id) in
  assert
    (List.map normalize_context_message (ok (Context.messages legacy))
     = List.map normalize_context_message (ok (Context.messages via_capability)));
  assert
    (normalize_entry_references (without_provenance (ok (View.render_markdown legacy)))
     = normalize_entry_references (without_provenance (ok (View.render_markdown via_capability))));
  assert
    (normalize_entry_references (without_provenance (ok (View.render_context legacy)))
     = normalize_entry_references (without_provenance (ok (View.render_context via_capability))))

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

let test_create_records_project_attachment () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "1") (fun () ->
          let path =
            ok (Store.create ~session_dir:directory ~id:"attached" ~cwd:"/tmp/work")
          in
          let fields = header_fields path in
          assert
            (List.assoc_opt "projectDir" fields
            = Some (`String (Unix.realpath project)));
          assert (List.assoc_opt "projectReadOnly" fields = Some (`Bool true));
          assert (List.assoc_opt "cwd" fields = Some (`String "/tmp/work"));
          let session = ok (Store.read ~session_dir:directory ~id:"attached") in
          assert (Session.cwd session = Some "/tmp/work"))))

let test_create_omits_project_attachment_by_default () =
  with_temp_dir (fun directory ->
      with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" None (fun () ->
          let path =
            ok (Store.create ~session_dir:directory ~id:"isolated" ~cwd:"/tmp/work")
          in
          let fields = header_fields path in
          assert (List.assoc_opt "projectDir" fields = None);
          assert (List.assoc_opt "projectReadOnly" fields = None))))

let test_fork_records_invocation_project () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      without_project_env (fun () ->
        let _ =
          ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work")
        in
        let entry_id =
          ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"hello")
        in
        with_project_env project "false" (fun () ->
          let path =
            ok (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id ~new_id:"fork-rw")
          in
          assert_header_project path (Unix.realpath project) false);
        with_project_env project "true" (fun () ->
          let path =
            ok (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id ~new_id:"fork-ro")
          in
          assert_header_project path (Unix.realpath project) true)))

let test_fork_does_not_restore_header_project () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      with_project_env project "true" (fun () ->
        let _source_path =
          ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work")
        in
        let entry_id =
          ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"hello")
        in
        without_project_env (fun () ->
          let path =
            ok (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id ~new_id:"fork-isolated")
          in
          assert_header_project_absent path)))

let test_import_records_invocation_project () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      let pi_dir = Filename.concat directory "pi" in
      let imported_dir = Filename.concat directory "imported" in
      Unix.mkdir project 0o755;
      without_project_env (fun () ->
        let source_path =
          ok (Store.create ~session_dir:pi_dir ~id:"pi" ~cwd:"/tmp/work")
        in
        let _ =
          ok (Store.append_message ~session_dir:pi_dir ~id:"pi" ~role:"user" ~text:"hello")
        in
        with_project_env project "false" (fun () ->
          let path =
            ok (Store.import_pi ~session_dir:imported_dir ~source_path ~new_id:"imported-rw")
          in
          assert_header_project path (Unix.realpath project) false);
        with_project_env project "true" (fun () ->
          let path =
            ok (Store.import_pi ~session_dir:imported_dir ~source_path ~new_id:"imported-ro")
          in
          assert_header_project path (Unix.realpath project) true)))

let test_import_does_not_restore_header_project () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      let pi_dir = Filename.concat directory "pi" in
      let imported_dir = Filename.concat directory "imported" in
      Unix.mkdir project 0o755;
      with_project_env project "true" (fun () ->
        let source_path =
          ok (Store.create ~session_dir:pi_dir ~id:"pi" ~cwd:"/tmp/work")
        in
        let _ =
          ok (Store.append_message ~session_dir:pi_dir ~id:"pi" ~role:"user" ~text:"hello")
        in
        without_project_env (fun () ->
          let path =
            ok (Store.import_pi ~session_dir:imported_dir ~source_path ~new_id:"imported-isolated")
          in
          assert_header_project_absent path)))

let test_network_header_records_effective_policy () =
  with_temp_dir (fun directory ->
      without_project_env (fun () ->
        with_env "BOILERPLATE_SANDBOX_NETWORK" (Some "LAN") (fun () ->
          let source_path =
            ok (Store.create ~session_dir:directory ~id:"network-source" ~cwd:"/tmp/work")
          in
          assert
            (List.assoc_opt "network" (header_fields source_path)
            = Some (`String "lan"));
          let entry_id =
            ok
              (Store.append_message ~session_dir:directory ~id:"network-source"
                 ~role:"user" ~text:"hello")
          in
          let fork_path =
            ok
              (Store.fork ~session_dir:directory ~source_id:"network-source"
                 ~entry_id ~new_id:"network-fork")
          in
          assert
            (List.assoc_opt "network" (header_fields fork_path)
            = Some (`String "lan"));
          let import_dir = Filename.concat directory "network-import" in
          Unix.mkdir import_dir 0o755;
          let import_path =
            ok
              (Store.import_pi ~session_dir:import_dir ~source_path
                 ~new_id:"network-imported")
          in
          assert
            (List.assoc_opt "network" (header_fields import_path)
            = Some (`String "lan")))))

let test_fork_preserves_source () =
  with_temp_dir (fun directory ->
      let source_path = ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work") in
      let first_id = ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"first") in
      let _second_id = ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"second") in
      let before = read_bytes source_path in
      let fork_path = ok (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:first_id ~new_id:"fork") in
      assert (read_bytes source_path = before);
      let fork = ok (Store.read ~session_dir:directory ~id:"fork") in
      assert (List.length (ok (Boilerplate.Session.active_path fork)) = 1);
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

let versioned_pi_source version =
  let header =
    Printf.sprintf
      "{\"type\":\"session\",\"version\":%d,\"id\":\"source-v%d\",\"timestamp\":\"2026-01-01T00:00:00Z\",\"cwd\":\"/source/work\"}\n"
      version version
  in
  let message id parent =
    let id_field =
      match id with
      | None -> ""
      | Some id -> Printf.sprintf ",\"id\":\"%s\"" id
    in
    let parent_json =
      match parent with
      | None -> "null"
      | Some id -> Printf.sprintf "\"%s\"" id
    in
    Printf.sprintf
      "{\"type\":\"message\"%s,\"parentId\":%s,\"timestamp\":\"2026-01-01T00:00:00Z\",\"message\":{\"role\":\"user\",\"content\":\"from pi\",\"timestamp\":0},\"future_entry\":true}\n"
      id_field parent_json
  in
  let compaction id parent first_kept =
    let id_field =
      match id with
      | None -> ""
      | Some id -> Printf.sprintf ",\"id\":\"%s\"" id
    in
    let parent_json =
      match parent with
      | None -> "null"
      | Some id -> Printf.sprintf "\"%s\"" id
    in
    Printf.sprintf
      "{\"type\":\"compaction\"%s,\"parentId\":%s,\"timestamp\":\"2026-01-01T00:00:00Z\",\"summary\":\"sum\",\"firstKeptEntryId\":\"%s\"}\n"
      id_field parent_json first_kept
  in
  let first_id = if version = 1 then None else Some "a" in
  let second_parent = if version = 1 then Some "ignored" else Some "a" in
  let third_id = if version = 1 then None else Some "c" in
  let third_parent = if version = 1 then Some "ignored" else Some "target" in
  let first_kept = if version = 1 then "target" else "a" in
  let body =
    message first_id None ^ message (Some "target") second_parent
    ^ compaction third_id third_parent first_kept
  in
  header ^ "\n" ^ body, body

let test_import_pi_accepts_all_versions () =
  with_temp_dir (fun directory ->
      List.iter
        (fun version ->
          let source_path =
            Filename.concat directory (Printf.sprintf "source-v%d.jsonl" version)
          in
          let source_text, raw_body = versioned_pi_source version in
          write_bytes source_path source_text;
          let before = read_bytes source_path in
          let destination_dir =
            Filename.concat directory (Printf.sprintf "imported-v%d" version)
          in
          let new_id = Printf.sprintf "imported-v%d" version in
          let destination =
            ok (Store.import_pi ~session_dir:destination_dir ~source_path ~new_id)
          in
          assert (read_bytes source_path = before);
          let session = ok (Store.read ~session_dir:destination_dir ~id:new_id) in
          assert (Session.header_version session = 3);
          assert (Session.cwd session = Some "/source/work");
          if version = 1 then (
            let entry_ids =
              List.map
                (fun entry ->
                  match entry.Session.id with
                  | Some id -> id
                  | None -> assert false)
                session.Session.entries
            in
            let parents =
              List.map (fun entry -> entry.Session.parent_id) session.Session.entries
            in
            assert (entry_ids = ["imported-1"; "target"; "imported-3"]);
            assert (parents = [None; Some "imported-1"; Some "target"]);
            assert (contains (read_bytes destination) "\"firstKeptEntryId\":\"target\""))
          else (
            let destination_text = read_bytes destination in
            let index = String.index destination_text '\n' in
            let destination_body =
              String.sub destination_text (index + 1)
                (String.length destination_text - index - 1)
            in
            assert (destination_body = raw_body)))
        [1; 2; 3])

let test_import_pi_preserves_header_timestamp () =
  with_temp_dir (fun directory ->
      List.iter
        (fun version ->
          let source_path =
            Filename.concat directory (Printf.sprintf "source-v%d.jsonl" version)
          in
          let source_text, _ = versioned_pi_source version in
          write_bytes source_path source_text;
          let destination_dir =
            Filename.concat directory (Printf.sprintf "timestamp-v%d" version)
          in
          let new_id = Printf.sprintf "timestamp-v%d" version in
          let destination =
            ok (Store.import_pi ~session_dir:destination_dir ~source_path ~new_id)
          in
          let fields = header_fields destination in
          if List.assoc_opt "timestamp" fields
             <> Some (`String "2026-01-01T00:00:00Z")
          then
            failwith
              (Printf.sprintf "version %d header timestamp was not preserved" version))
        [1; 2; 3])

let test_import_pi_preserves_file_mtime () =
  with_temp_dir (fun directory ->
      let source_path = Filename.concat directory "source.jsonl" in
      let source_text, _ = versioned_pi_source 3 in
      write_bytes source_path source_text;
      let source_atime = 1600000000.0 in
      let source_mtime = 1600000001.0 in
      Unix.utimes source_path source_atime source_mtime;
      let destination_dir = Filename.concat directory "imported" in
      let destination =
        ok
          (Store.import_pi ~session_dir:destination_dir ~source_path
             ~new_id:"imported")
      in
      let destination_stat = Unix.stat destination in
      if
        abs_float (destination_stat.Unix.st_atime -. source_atime) > 0.001
        || abs_float (destination_stat.Unix.st_mtime -. source_mtime) > 0.001
      then failwith "import did not preserve the source file times")

let test_import_pi_without_usable_header_timestamp_writes_a_fallback () =
  with_temp_dir (fun directory ->
      let cases =
        [ "absent", "{\"type\":\"session\",\"version\":3,\"id\":\"source-absent\"}\n";
          "empty",
          "{\"type\":\"session\",\"version\":3,\"id\":\"source-empty\",\"timestamp\":\"\"}\n";
          "non-string",
          "{\"type\":\"session\",\"version\":3,\"id\":\"source-non-string\",\"timestamp\":123}\n" ]
      in
      List.iter
        (fun (name, header) ->
          let source_path = Filename.concat directory (name ^ ".jsonl") in
          write_bytes source_path header;
          let destination =
            ok
              (Store.import_pi ~session_dir:directory ~source_path
                 ~new_id:("imported-" ^ name))
          in
          match List.assoc_opt "timestamp" (header_fields destination) with
          | Some (`String value) when value <> "" -> ()
          | _ ->
            failwith
              ("import without a usable source timestamp did not write a fallback for "
             ^ name))
        cases)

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
      expect_store_error
        "version 1 sessions must be migrated with import-pi before mutation"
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
      let v1_before = read_bytes v1_path in
      let _ =
        ok
          (Store.import_pi ~session_dir:imported_dir ~source_path:v1_path
             ~new_id:"imported-v1")
      in
      assert (read_bytes v1_path = v1_before);
      let migrated = ok (Store.read ~session_dir:imported_dir ~id:"imported-v1") in
      assert (Session.header_version migrated = 3))

let test_version_one_mutation_guard () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"v1" ~cwd:"/tmp/work") in
      let path = Store.session_path directory "v1" in
      write_version_one_session path "v1";
      let before = read_bytes path in
      let expected =
        "version 1 sessions must be migrated with import-pi before mutation"
      in
      let check f =
        (match f () with
         | Error error -> assert (error = expected)
         | Ok _ -> failwith "version 1 mutation was accepted");
        assert (read_bytes path = before)
      in
      check (fun () ->
          Store.append_message ~session_dir:directory ~id:"v1" ~role:"invalid"
            ~text:"text");
      check (fun () ->
          Store.append_message_unlocked ~session_dir:directory ~id:"v1"
            ~role:"user" ~text:"text");
      check (fun () ->
          Store.append_turn ~session_dir:directory ~id:"v1" ~prompt:"p" ~reply:"r");
      check (fun () ->
          Store.append_turn_unlocked ~session_dir:directory ~id:"v1" ~prompt:"p"
            ~reply:"r");
      check (fun () ->
          Store.append_tool_call ~session_dir:directory ~id:"v1" ~text:""
            ~calls:["", "shell", `Assoc []]);
      check (fun () ->
          Store.append_tool_call_unlocked ~session_dir:directory ~id:"v1" ~text:""
            ~calls:["", "shell", `Assoc []]);
      check (fun () ->
          Store.append_tool_result ~session_dir:directory ~id:"v1" ~tool_call_id:""
            ~tool_name:"" ~text:"out" ~is_error:false);
      check (fun () ->
          Store.append_tool_result_unlocked ~session_dir:directory ~id:"v1"
            ~tool_call_id:"" ~tool_name:"" ~text:"out" ~is_error:false);
      check (fun () ->
          Store.append_tool_result_with_details ~session_dir:directory ~id:"v1"
            ~tool_call_id:"" ~tool_name:"" ~text:"out" ~is_error:false ~details:None);
      check (fun () ->
          Store.append_tool_result_with_details_unlocked ~session_dir:directory ~id:"v1"
            ~tool_call_id:"" ~tool_name:"" ~text:"out" ~is_error:false ~details:None);
      check (fun () ->
          Store.append_usage ~session_dir:directory ~id:"v1" ~model_calls:1
            ~usage:Model.empty_usage);
      check (fun () ->
          Store.append_usage_unlocked ~session_dir:directory ~id:"v1" ~model_calls:1
            ~usage:Model.empty_usage);
      check (fun () ->
          Store.compact ~session_dir:directory ~id:"v1" ~first_kept_entry_id:""
            ~summary:"");
      check (fun () ->
          Store.compact_unlocked ~session_dir:directory ~id:"v1"
            ~first_kept_entry_id:"" ~summary:"");
      check (fun () ->
          Store.compact_auto ~session_dir:directory ~id:"v1" ~keep_user_turns:(-1));
      check (fun () ->
          Store.compact_auto_unlocked ~session_dir:directory ~id:"v1"
            ~keep_user_turns:(-1));
      check (fun () -> Store.rollback ~session_dir:directory ~id:"v1" ~target_id:"");
      check (fun () ->
          Store.append_context_edit ~session_dir:directory ~id:"v1" ~target_id:""
            ~replacement:(`String "invalid"));
      check (fun () ->
          Store.append_branch_summary ~session_dir:directory ~id:"v1" ~summary:"");
      check (fun () ->
          Store.append_custom_message ~session_dir:directory ~id:"v1" ~content:`Null);
      check (fun () ->
          Store.fork ~session_dir:directory ~source_id:"v1" ~entry_id:""
            ~new_id:"../bad");
      check (fun () ->
          Store.fork ~session_dir:directory ~source_id:"v1" ~entry_id:""
            ~new_id:"fork-v1");
      assert (not (Sys.file_exists (Store.session_path directory "fork-v1"))))

let test_import_pi_failures_leave_no_destination () =
  with_temp_dir (fun directory ->
      let malformed_path = Filename.concat directory "malformed.jsonl" in
      write_bytes malformed_path
        "{\"type\":\"session\",\"version\":3,\"id\":\"bad-source\"}\n{\"type\":\"message\",\"id\":\"a\",\"parentId\":\"missing\"}\n";
      let malformed_before = read_bytes malformed_path in
      let malformed_dir = Filename.concat directory "malformed-import" in
      expect_store_error "missing parent entry missing"
        (Store.import_pi ~session_dir:malformed_dir ~source_path:malformed_path
           ~new_id:"bad-dest");
      assert (not (Sys.file_exists (Store.session_path malformed_dir "bad-dest")));
      assert (read_bytes malformed_path = malformed_before);
      let valid_path = Filename.concat directory "valid.jsonl" in
      write_bytes valid_path
        "{\"type\":\"session\",\"version\":2,\"id\":\"good-source\"}\n{\"type\":\"message\",\"id\":\"a\",\"parentId\":null}\n";
      let valid_before = read_bytes valid_path in
      let collision_dir = Filename.concat directory "collision" in
      let existing = ok (Store.create ~session_dir:collision_dir ~id:"taken" ~cwd:"/tmp/work") in
      let existing_before = read_bytes existing in
      expect_store_error "File exists"
        (Store.import_pi ~session_dir:collision_dir ~source_path:valid_path
           ~new_id:"taken");
      assert (read_bytes existing = existing_before);
      assert (read_bytes valid_path = valid_before);
      expect_store_error "refusing to overwrite the pi input"
        (Store.import_pi ~session_dir:(Filename.dirname valid_path)
           ~source_path:valid_path ~new_id:"valid");
      assert (read_bytes valid_path = valid_before);
      let bad_v1_path = Filename.concat directory "bad-v1.jsonl" in
      write_bytes bad_v1_path
        "{\"type\":\"session\",\"version\":1,\"id\":\"bad-v1\"}\n{\"type\":\"compaction\",\"id\":\"c\",\"parentId\":null,\"firstKeptEntryId\":\"missing\"}\n";
      let bad_v1_before = read_bytes bad_v1_path in
      let bad_v1_dir = Filename.concat directory "bad-v1-import" in
      expect_store_error "does not name a source entry"
        (Store.import_pi ~session_dir:bad_v1_dir ~source_path:bad_v1_path
           ~new_id:"bad-v1-dest");
      assert (not (Sys.file_exists (Store.session_path bad_v1_dir "bad-v1-dest")));
      assert (read_bytes bad_v1_path = bad_v1_before))

let test_import_pi_workspace_failure_cleans_destination () =
  with_temp_dir (fun directory ->
      let source_path = Filename.concat directory "source.jsonl" in
      write_bytes source_path
        "{\"type\":\"session\",\"version\":3,\"id\":\"source\"}\n{\"type\":\"message\",\"id\":\"a\",\"parentId\":null}\n";
      let before = read_bytes source_path in
      let destination_dir = Filename.concat directory "imported" in
      Unix.mkdir destination_dir 0o755;
      let workspace = Store.workspace_path destination_dir "imported" in
      write_bytes workspace "keep";
      expect_store_error "Not a directory"
        (Store.import_pi ~session_dir:destination_dir ~source_path ~new_id:"imported");
      assert (not (Sys.file_exists (Store.session_path destination_dir "imported")));
      assert (read_bytes workspace = "keep");
      assert (read_bytes source_path = before))

let test_fork_rollback_prefix_restores_requested_leaf () =
  with_temp_dir (fun directory ->
      let source_path = ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work") in
      let first = ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"first") in
      let second = ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"second") in
      let rollback =
        ok (Store.rollback ~session_dir:directory ~id:"source" ~target_id:first)
      in
      let source = ok (Store.read ~session_dir:directory ~id:"source") in
      let path = ok (Session.path_to source rollback) in
      let copied =
        String.concat ""
          (List.map (fun entry -> Session.raw_line entry ^ "\n") path)
      in
      let before = read_bytes source_path in
      let fork_path =
        ok
          (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:rollback
             ~new_id:"fork")
      in
      assert (read_bytes source_path = before);
      let fork = ok (Store.read ~session_dir:directory ~id:"fork") in
      let active = ok (Session.active_path fork) in
      let active_ids =
        List.map
          (fun entry ->
            match entry.Session.id with
            | Some id -> id
            | None -> assert false)
          active
      in
      assert (active_ids = [first; second; rollback]);
      assert (List.length fork.Session.entries = 4);
      let marker = List.nth fork.Session.entries 3 in
      let copied_ids =
        List.filter_map (fun entry -> entry.Session.id) path
      in
      (match marker.Session.id with
       | Some id -> assert (id <> "fork" && not (List.mem id copied_ids))
       | None -> assert false);
      assert (marker.Session.parent_id = Some rollback);
      (match Session.json marker with
       | `Assoc fields ->
         assert
           (List.assoc_opt "customType" fields
            = Some (`String "boilerplate.rollback"));
         (match List.assoc_opt "data" fields with
          | Some (`Assoc data) ->
            assert (List.assoc_opt "targetId" data = Some (`String rollback))
          | _ -> assert false)
       | _ -> assert false);
      let destination_text = read_bytes fork_path in
      let index = String.index destination_text '\n' in
      let destination_body =
        String.sub destination_text (index + 1)
          (String.length destination_text - index - 1)
      in
      assert (String.starts_with ~prefix:copied destination_body))

let test_fork_accepts_version_two_and_copies_raw_lines () =
  with_temp_dir (fun directory ->
      let source_path = Filename.concat directory "source-v2.jsonl" in
      let first_raw =
        "{ \"type\":\"message\", \"id\":\"a\", \"parentId\":null, \"future\":true }"
      in
      let second_raw =
        "{\"type\":\"message\",\"id\":\"b\",\"parentId\":\"a\",\"future\":false}"
      in
      write_bytes source_path
        ("{\"type\":\"session\",\"version\":2,\"id\":\"source-v2\"}\n"
         ^ first_raw ^ "\n" ^ second_raw ^ "\n");
      let before = read_bytes source_path in
      let fork_path =
        ok
          (Store.fork ~session_dir:directory ~source_id:"source-v2" ~entry_id:"b"
             ~new_id:"fork-v2")
      in
      assert (read_bytes source_path = before);
      let fork = ok (Store.read ~session_dir:directory ~id:"fork-v2") in
      assert (Session.header_version fork = 3);
      assert (List.length fork.Session.entries = 2);
      let destination_text = read_bytes fork_path in
      let index = String.index destination_text '\n' in
      let destination_body =
        String.sub destination_text (index + 1)
          (String.length destination_text - index - 1)
      in
      assert (destination_body = first_raw ^ "\n" ^ second_raw ^ "\n"))

let test_fork_failures_leave_no_destination () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work") in
      let first =
        ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"first")
      in
      let source_path = Store.session_path directory "source" in
      let before = read_bytes source_path in
      expect_store_error "entry missing not found"
        (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:"missing"
           ~new_id:"missing-fork");
      assert (not (Sys.file_exists (Store.session_path directory "missing-fork")));
      expect_store_error "destination id"
        (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:first
           ~new_id:first);
      assert (not (Sys.file_exists (Store.session_path directory first)));
      assert (read_bytes source_path = before);
      let branch_path = Filename.concat directory "branch-source.jsonl" in
      write_bytes branch_path
        "{\"type\":\"session\",\"version\":3,\"id\":\"branch-source\"}\n{\"type\":\"message\",\"id\":\"a\",\"parentId\":null}\n{\"type\":\"message\",\"id\":\"b\",\"parentId\":\"a\"}\n{\"type\":\"message\",\"id\":\"x\",\"parentId\":\"a\"}\n{\"type\":\"custom\",\"id\":\"r\",\"parentId\":\"b\",\"customType\":\"boilerplate.rollback\",\"data\":{\"targetId\":\"x\"}}\n";
      let branch_before = read_bytes branch_path in
      expect_store_error "does not name a source entry"
        (Store.fork ~session_dir:directory ~source_id:"branch-source" ~entry_id:"r"
           ~new_id:"unevaluable");
      assert (not (Sys.file_exists (Store.session_path directory "unevaluable")));
      assert (read_bytes branch_path = branch_before);
      let _ = ok (Store.create ~session_dir:directory ~id:"empty" ~cwd:"/tmp/work") in
      expect_store_error "cannot fork an empty session"
        (Store.fork ~session_dir:directory ~source_id:"empty" ~entry_id:"missing"
           ~new_id:"empty-fork");
      assert (not (Sys.file_exists (Store.session_path directory "empty-fork"))))

let test_fork_workspace_failure_cleans_destination () =
  with_temp_dir (fun directory ->
      let source_path = ok (Store.create ~session_dir:directory ~id:"source" ~cwd:"/tmp/work") in
      let first = ok (Store.append_message ~session_dir:directory ~id:"source" ~role:"user" ~text:"first") in
      let before = read_bytes source_path in
      let workspace = Store.workspace_path directory "fork" in
      write_bytes workspace "keep";
      expect_store_error "Not a directory"
        (Store.fork ~session_dir:directory ~source_id:"source" ~entry_id:first
           ~new_id:"fork");
      assert (not (Sys.file_exists (Store.session_path directory "fork")));
      assert (read_bytes workspace = "keep");
      assert (read_bytes source_path = before))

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
      | Error error ->
        assert (Boilerplate.Compaction.is_nothing_to_compact error);
        assert (read_bytes path = before)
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

let test_capability_unlocked_compaction_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, capability_dir, capability = make_capability_pair directory in
      let messages =
        ["user", "first"; "assistant", "answer one"; "user", "second";
         "assistant", "answer two"; "user", "third"]
      in
      List.iter
        (fun (role, text) ->
          let _ =
            ok (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role ~text)
          in
          let _ = ok (capability.append_message ~id:"demo" ~role ~text) in
          ())
        messages;
      let _ =
        ok
          (Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
               Store.compact_auto_unlocked ~session_dir:legacy_dir ~id:"demo"
                 ~keep_user_turns:1))
      in
      let _ =
        ok
          (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
               capability.compact_auto_unlocked ~id:"demo" ~keep_user_turns:1))
      in
      assert_projection_parity legacy_dir "demo" capability;
      let target directory =
        let session = ok (Store.read ~session_dir:directory ~id:"demo") in
        let active = ok (Session.active_path session) in
        match active with
        | entry :: _ -> (
          match entry.Session.id with
          | Some id -> id
          | None -> failwith "active entry has no id")
        | [] -> failwith "active path is empty"
      in
      let legacy_target = target legacy_dir in
      let capability_target = target capability_dir in
      let _ =
        ok
          (Store.with_run_lock ~session_dir:legacy_dir ~id:"demo" (fun () ->
               Store.compact_unlocked ~session_dir:legacy_dir ~id:"demo"
                 ~first_kept_entry_id:legacy_target ~summary:"checkpoint"))
      in
      let _ =
        ok
          (Store.with_capability_run_lock capability ~id:"demo" (fun () ->
               capability.compact_unlocked ~id:"demo"
                 ~first_kept_entry_id:capability_target ~summary:"checkpoint"))
      in
      assert_projection_parity legacy_dir "demo" capability;
      let before = read_bytes (Store.session_path capability_dir "demo") in
      (match capability.compact_auto_unlocked ~id:"demo" ~keep_user_turns:(-1) with
       | Error error -> assert (contains error "non-negative")
       | Ok _ -> failwith "negative unlocked keep count was accepted");
      assert (read_bytes (Store.session_path capability_dir "demo") = before))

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

let test_usage_append_and_capability_parity () =
  with_temp_dir (fun directory ->
      let legacy_dir, _, capability = make_capability_pair directory in
      let usage =
        { Model.prompt_tokens = Some 10; completion_tokens = Some 2;
          total_tokens = Some 12; cached_prompt_tokens = Some 3;
          cache_creation_tokens = Some 1; cost = None }
      in
      let _ =
        ok
          (Store.append_message ~session_dir:legacy_dir ~id:"demo" ~role:"user"
             ~text:"question")
      in
      let _ =
        ok (capability.append_message ~id:"demo" ~role:"user" ~text:"question")
      in
      let _ =
        ok
          (Store.append_usage ~session_dir:legacy_dir ~id:"demo" ~model_calls:2
             ~usage)
      in
      let _ = ok (capability.append_usage ~id:"demo" ~model_calls:2 ~usage) in
      let _ =
        ok
          (Store.append_usage_unlocked ~session_dir:legacy_dir ~id:"demo"
             ~model_calls:2 ~usage)
      in
      let _ =
        ok (capability.append_usage_unlocked ~id:"demo" ~model_calls:2 ~usage)
      in
      let legacy = ok (Store.read ~session_dir:legacy_dir ~id:"demo") in
      let via_capability = ok (capability.read ~id:"demo") in
      assert (List.length legacy.Session.entries = 3);
      assert (List.length via_capability.Session.entries = 3);
      assert (List.length (ok (Session.active_path legacy)) = 1);
      assert (ok (Context.messages legacy) = ok (Context.messages via_capability));
      let usage_entries session =
        List.filter (fun entry -> entry.Session.kind = "usage") session.Session.entries
      in
      assert (List.length (usage_entries legacy) = 2);
      assert (List.length (usage_entries via_capability) = 2);
      List.iter
        (fun entry ->
          match Session.json entry with
          | `Assoc fields ->
            assert (List.assoc_opt "modelCalls" fields = Some (`Int 2));
            assert
              (List.assoc_opt "usage" fields = Some (Model.usage_to_json usage))
          | _ -> failwith "usage entry is not an object")
        (usage_entries legacy);
      assert_projection_parity legacy_dir "demo" capability)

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

let test_ensure_session_dir () =
  with_temp_dir (fun directory ->
      let session_dir = Filename.concat directory "nested/sessions" in
      assert (ok (Store.ensure_session_dir ~session_dir) = ());
      assert (Sys.is_directory session_dir);
      assert (ok (Store.ensure_session_dir ~session_dir) = ());
      let file = Filename.concat directory "session-file" in
      write_bytes file "keep";
      expect_store_error "Not a directory"
        (Store.ensure_session_dir ~session_dir:file);
      assert (read_bytes file = "keep"))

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

let test_run_lock_busy_fails_fast () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"locked" ~cwd:"/tmp") in
      let marker = Filename.concat directory "held" in
      let pid = Unix.fork () in
      if pid = 0 then (
        let status =
          match
            Store.with_run_lock ~session_dir:directory ~id:"locked" (fun () ->
                let channel = open_out marker in
                output_string channel "held";
                close_out channel;
                Unix.sleepf 5.0;
                Ok ())
          with
          | Ok () -> 0
          | Error _ -> 2
        in
        Unix._exit status)
      else
        Fun.protect
          ~finally:(fun () ->
            (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
            try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())
          (fun () ->
            let deadline = Unix.gettimeofday () +. 5.0 in
            while
              (not (Sys.file_exists marker)) && Unix.gettimeofday () < deadline
            do
              ignore (Unix.select [] [] [] 0.02)
            done;
            assert (Sys.file_exists marker);
            let started = Unix.gettimeofday () in
            let result =
              Store.with_run_lock ~session_dir:directory ~id:"locked" (fun () ->
                  failwith "busy run lock invoked its callback")
            in
            let elapsed = Unix.gettimeofday () -. started in
            assert (elapsed < 1.0);
            match result with
            | Error message ->
              assert (contains message "already active in another process");
              assert (contains message "/new")
            | Ok _ -> failwith "busy run lock unexpectedly succeeded"))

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

let test_custom_context_edit_preserves_arbitrary_json () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let target =
        ok
          (Store.append_custom_message ~session_dir:directory ~id:"demo"
             ~content:(`Assoc ["before", `Int 1]))
      in
      let replacement = `Assoc ["after", `Int 2; "nil", `Null] in
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo"
             ~target_id:target
             ~replacement:(`Assoc ["content", replacement]))
      in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert (List.length messages = 1);
      assert ((List.hd messages).Context.content = replacement))

let test_custom_context_edit_rejects_images () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let target =
        ok
          (Store.append_custom_message ~session_dir:directory ~id:"demo"
             ~content:(`Assoc ["before", `Int 1]))
      in
      let raw = "\137PNG\013\010\026\010custom" in
      let image =
        ok (Image.validate ~mime_type:"image/png" ~data:(Image.encode_base64 raw))
      in
      let before = read_bytes path in
      expect_store_error "image content"
        (Store.append_context_edit ~session_dir:directory ~id:"demo"
           ~target_id:target
           ~replacement:
             (`Assoc ["content", `List [Image.to_json image]]));
      assert (read_bytes path = before))

let test_context_edit_image_validation () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let user_target =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"user"
              ~text:"original")
      in
      let assistant_target =
        ok (Store.append_message ~session_dir:directory ~id:"demo" ~role:"assistant"
              ~text:"answer")
      in
      let raw = "\137PNG\013\010\026\010context" in
      let image =
        ok (Image.validate ~mime_type:"image/png" ~data:(Image.encode_base64 raw))
      in
      let valid_content = Image.make_user_content ~text:"look" [image] in
      let expect_unchanged target replacement fragment =
        let before = read_bytes path in
        expect_store_error fragment
          (Store.append_context_edit ~session_dir:directory ~id:"demo" ~target_id:target
             ~replacement);
        assert (read_bytes path = before)
      in
      expect_unchanged user_target
        (`Assoc
          ["content",
           `List
             [`Assoc ["type", `String "image"; "mimeType", `String "image/png";
                      "data", `String "!!!!"]]])
        "invalid character";
      expect_unchanged assistant_target (`Assoc ["content", valid_content])
        "user message";
      expect_unchanged user_target (`Assoc ["content", `Int 1]) "string or an array";
      let too_many = `List (List.init 5 (fun _ -> Image.to_json image)) in
      expect_unchanged user_target (`Assoc ["content", too_many]) "exceeds 4 images";
      let mismatched =
        `List
          [`Assoc ["type", `String "image"; "mimeType", `String "image/jpeg";
                   "data", `String (Image.encode_base64 raw)]]
      in
      expect_unchanged user_target (`Assoc ["content", mismatched]) "does not match";
      let _ =
        ok
          (Store.append_context_edit ~session_dir:directory ~id:"demo"
             ~target_id:user_target ~replacement:(`Assoc ["content", valid_content]))
      in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert (contains
                (Yojson.Basic.to_string (List.hd messages).Context.content)
                "\"type\":\"image\""))

let test_content_valued_store_appends () =
  with_temp_dir (fun directory ->
      let path = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let raw = "\137PNG\013\010\026\010append" in
      let image =
        ok (Image.validate ~mime_type:"image/png" ~data:(Image.encode_base64 raw))
      in
      let content = Image.make_user_content ~text:"look" [image] in
      let _ =
        ok
          (Store.append_message_content_unlocked ~session_dir:directory ~id:"demo"
             ~role:"user" ~content)
      in
      let _ =
        ok
          (Store.append_turn_content_unlocked ~session_dir:directory ~id:"demo"
             ~prompt:content ~reply:"reply")
      in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert (List.map (fun message -> message.Context.role) messages
              = ["user"; "user"; "assistant"]);
      assert (contains
                (Yojson.Basic.to_string (List.hd messages).Context.content)
                "\"type\":\"image\"");
      let malformed =
        `List
          [`Assoc ["type", `String "image"; "mimeType", `String "image/png";
                   "data", `String "!!!!"]]
      in
      let before = read_bytes path in
      expect_store_error "invalid character"
        (Store.append_message_content_unlocked ~session_dir:directory ~id:"demo"
           ~role:"user" ~content:malformed);
      assert (read_bytes path = before);
      expect_store_error "invalid character"
        (Store.append_custom_message ~session_dir:directory ~id:"demo"
           ~content:malformed);
      assert (read_bytes path = before);
      expect_store_error "string or an array"
        (Store.append_message_content_unlocked ~session_dir:directory ~id:"demo"
           ~role:"user" ~content:(`Int 1));
      assert (read_bytes path = before);
      expect_store_error "user messages"
        (Store.append_message_content_unlocked ~session_dir:directory ~id:"demo"
           ~role:"assistant" ~content);
      assert (read_bytes path = before))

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

let test_usage_metadata () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      let metadata : Model_profile.metadata =
        { provider = "local"; model_id = "model"; profile = Some "routine";
          thinking = "high" }
      in
      let _ =
        ok
          (Store.append_usage_with_metadata ~session_dir:directory ~id:"demo"
             ~model_calls:1 ~usage:Model.empty_usage ~metadata)
      in
      let session = ok (Store.read ~session_dir:directory ~id:"demo") in
      let usage =
        List.find (fun entry -> entry.Session.kind = "usage") session.Session.entries
      in
      let json = Boilerplate.Util.field "model" (Session.json usage) in
      match json with
      | Some json -> (
        match Model_profile.metadata_of_json json with
        | Some effective ->
          assert (effective.provider = "local");
          assert (effective.model_id = "model");
          assert (effective.profile = Some "routine");
          assert (effective.thinking = "high")
        | None -> failwith "usage metadata did not round-trip")
      | None -> failwith "usage entry has no effective model metadata")

let test_session_names () =
  with_temp_dir (fun directory ->
      let store = Store.jsonl ~session_dir:directory in
      ignore (ok (store.create ~id:"named" ~cwd:"/tmp/work"));
      let unnamed = ok (store.read ~id:"named") in
      assert (ok (Session.display_name unnamed) = None);
      ignore
        (ok
           (store.append_message ~id:"named" ~role:"user"
              ~text:"  Fix\n  the bug  "));
      let session = ok (store.read ~id:"named") in
      assert (ok (Session.display_name session) = Some "Fix the bug");
      ignore
        (ok (store.set_session_name ~id:"named" ~name:"  Rename\n  me "));
      let session = ok (store.read ~id:"named") in
      assert (ok (Session.display_name session) = Some "Rename me");
      assert (ok (Session.explicit_name session) = Some "Rename me");
      assert (List.length (ok (Context.messages session)) = 1);
      ignore (ok (store.set_session_name ~id:"named" ~name:"   "));
      let session = ok (store.read ~id:"named") in
      assert (ok (Session.explicit_name session) = Some "");
      assert (ok (Session.display_name session) = Some "Fix the bug");
      assert
        (match
           store.set_session_name ~id:"named" ~name:(String.make 257 'x')
         with
         | Error error -> contains error "exceeds 256 bytes"
         | Ok _ -> false))

let test_create_subagent_header () =
  with_temp_dir (fun directory ->
      ignore
        (ok
           (Store.create_subagent ~session_dir:directory
              ~id:"parent-sub-0-aaaaaa" ~cwd:"/tmp/work" ~parent_id:"parent"
              ~depth:2));
      let session =
        ok (Store.read ~session_dir:directory ~id:"parent-sub-0-aaaaaa")
      in
      (match Session.subagent session with
       | Some marker ->
         assert (marker.Session.parent_id = "parent");
         assert (marker.Session.depth = 2)
       | None -> failwith "subagent marker missing from created child header");
      assert (Sys.file_exists (Store.workspace_path directory "parent-sub-0-aaaaaa"));
      let plain_header =
        Yojson.Basic.to_string (Session.header_json ~id:"plain" ~cwd:"/tmp/work"
          ~timestamp:"T" ())
      in
      assert (not (contains plain_header "subagent"));
      expect_store_error "invalid session id"
        (Store.create_subagent ~session_dir:directory ~id:"bad/id"
           ~cwd:"/tmp/work" ~parent_id:"parent" ~depth:1);
      expect_store_error "invalid subagent parent id"
        (Store.create_subagent ~session_dir:directory ~id:"child-1"
           ~cwd:"/tmp/work" ~parent_id:"" ~depth:1);
      expect_store_error "invalid subagent depth"
        (Store.create_subagent ~session_dir:directory ~id:"child-2"
           ~cwd:"/tmp/work" ~parent_id:"parent" ~depth:0);
      assert (not (Sys.file_exists (Store.session_path directory "child-2"))))

let test_resume_subagent_omits_usage_entries () =
  with_temp_dir (fun directory ->
      let _ =
        ok
          (Store.create_subagent ~session_dir:directory ~id:"source"
             ~cwd:"/tmp" ~parent_id:"parent" ~depth:1)
      in
      let _ =
        ok
          (Store.append_message ~session_dir:directory ~id:"source"
             ~role:"user" ~text:"original task")
      in
      let _ =
        ok
          (Store.append_usage ~session_dir:directory ~id:"source" ~model_calls:1
             ~usage:Model.empty_usage)
      in
      let _ =
        ok
          (Store.resume_subagent ~session_dir:directory ~id:"destination"
             ~cwd:"/tmp" ~parent_id:"parent" ~depth:1 ~resume_from:"source")
      in
      let resumed =
        ok (Store.read ~session_dir:directory ~id:"destination")
      in
      assert
        (List.exists (fun entry -> entry.Session.kind = "message")
           resumed.Session.entries);
      assert
        (List.for_all (fun entry -> entry.Session.kind <> "usage")
           resumed.Session.entries))

let () =
  test_create_subagent_header ();
  test_resume_subagent_omits_usage_entries ();
  test_normalize_entry_references ();
  test_session_names ();
  test_usage_metadata ();
  test_create_append_and_view ();
  test_create_records_project_attachment ();
  test_create_omits_project_attachment_by_default ();
  test_fork_records_invocation_project ();
  test_fork_does_not_restore_header_project ();
  test_import_records_invocation_project ();
  test_import_does_not_restore_header_project ();
  test_network_header_records_effective_policy ();
  test_fork_preserves_source ();
  test_import_pi_preserves_input ();
  test_import_pi_accepts_all_versions ();
  test_import_pi_preserves_header_timestamp ();
  test_import_pi_preserves_file_mtime ();
  test_import_pi_without_usable_header_timestamp_writes_a_fallback ();
  test_import_pi_failures_leave_no_destination ();
  test_import_pi_workspace_failure_cleans_destination ();
  test_invalid_role_is_rejected ();
  test_append_validation ();
  test_version_one_mutation_guard ();
  test_fork_error_paths ();
  test_fork_rollback_prefix_restores_requested_leaf ();
  test_fork_accepts_version_two_and_copies_raw_lines ();
  test_fork_failures_leave_no_destination ();
  test_fork_workspace_failure_cleans_destination ();
  test_import_pi_error_paths ();
  test_rollback_preserves_history_and_restores_parent ();
  test_compaction_appends_checkpoint ();
  test_compact_auto_reduces_context ();
  test_compact_auto_rejects_short_session ();
  test_compact_auto_keep_all_is_noop ();
  test_tool_result_details ();
  test_usage_append_and_capability_parity ();
  test_header_id_mismatch_is_rejected ();
  test_ensure_session_dir ();
  test_jsonl_constructor_is_pure ();
  test_capability_projection_parity ();
  test_capability_run_lock_and_unlocked_operations ();
  test_run_lock_busy_fails_fast ();
  test_capability_compact_rollback_parity ();
  test_capability_compact_auto_context_parity ();
  test_capability_unlocked_compaction_parity ();
  test_capability_fork_import_source_preservation ();
  test_capability_validation_parity ();
  test_unlocked_append_parity ();
  test_context_edit_append_preserves_raw_history ();
  test_context_edit_last_edit_wins ();
  test_context_edit_can_follow_deletion ();
  test_context_edit_and_custom_append_validation ();
  test_custom_context_edit_preserves_arbitrary_json ();
  test_custom_context_edit_rejects_images ();
  test_context_edit_image_validation ();
  test_content_valued_store_appends ();
  test_context_edit_compaction_boundaries ();
  test_context_edit_ignores_inactive_branch ();
  test_capability_context_append_parity ();
  print_endline "test_store: ok"
