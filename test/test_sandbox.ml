module Docs = Boilerplate.Docs
module Sandbox = Boilerplate.Sandbox
module Tool = Boilerplate.Tool
module Runtime_visibility = Boilerplate.Runtime_visibility
module Prompt_runtime = Boilerplate.Prompt_runtime

let missing_session_dir () =
  let path = Filename.temp_file "boilerplate-sandbox" "" in
  Sys.remove path;
  path

let test_default_capability_uses_execute () =
  assert (Sandbox.default_capability.Sandbox.execute == Sandbox.execute)

let test_tool_execute_delegates_to_default_capability () =
  assert (Tool.execute == Sandbox.default_capability.Sandbox.execute);
  assert
    (Tool.execute_with_timeout
     == Sandbox.default_capability.Sandbox.execute_with_timeout)

let test_tool_output_limit_matches_sandbox () =
  assert (Sandbox.max_output_bytes = 1_048_576);
  assert (Tool.max_output_bytes = Sandbox.max_output_bytes)

let test_custom_capability_returns_ok_verbatim () =
  let session_dir = missing_session_dir () in
  let marker = session_dir ^ ".process-marker" in
  let argv = ["/bin/touch"; marker] in
  let expected_output : Sandbox.output =
    { Sandbox.stdout = "injected stdout";
      stderr = "injected stderr";
      exit_code = 23;
      truncated = true }
  in
  let expected = Ok expected_output in
  let seen = ref None in
  let capability : Sandbox.capability =
    { Sandbox.execute =
        (fun ~session_dir:actual_session_dir ~id:actual_id ~argv:actual_argv ->
          seen := Some (actual_session_dir, actual_id, actual_argv);
          expected);
      execute_with_timeout =
        (fun ~session_dir:_ ~id:_ ~timeout_seconds:_ ~argv:_ -> expected) }
  in
  let result = capability.Sandbox.execute ~session_dir ~id:"demo" ~argv in
  assert (result = expected);
  assert (!seen = Some (session_dir, "demo", argv));
  let timed =
    capability.Sandbox.execute_with_timeout ~session_dir ~id:"demo"
      ~timeout_seconds:3 ~argv
  in
  assert (timed = expected);
  assert (not (Sys.file_exists marker))

let test_custom_capability_returns_error_verbatim () =
  let session_dir = missing_session_dir () in
  let marker = session_dir ^ ".process-marker" in
  let argv = ["/bin/touch"; marker] in
  let expected : (Sandbox.output, string) result = Error "injected failure" in
  let capability : Sandbox.capability =
    { Sandbox.execute = (fun ~session_dir:_ ~id:_ ~argv:_ -> expected);
      execute_with_timeout =
        (fun ~session_dir:_ ~id:_ ~timeout_seconds:_ ~argv:_ -> expected) }
  in
  let result = capability.Sandbox.execute ~session_dir ~id:"demo" ~argv in
  assert (result = expected);
  assert (not (Sys.file_exists marker))

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let write_text path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let read_text path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let rec remove_tree path =
  try
    if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
      Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path
  with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let test_mount_structural_validation () =
  let root = Filename.concat (Sys.getcwd ()) ".sandbox-mount-test" in
  remove_tree root;
  Unix.mkdir root 0o755;
  Fun.protect
    ~finally:(fun () -> remove_tree root)
    (fun () ->
      let session_dir = Filename.concat root "sessions" in
      let workspace = Filename.concat session_dir "demo.workspace" in
      let ro = Filename.concat root "ro" in
      let rw = Filename.concat root "rw" in
      List.iter (fun path -> Unix.mkdir path 0o755)
        [session_dir; workspace; ro; rw];
      let sandbox = Filename.concat root "fake-sandbox" in
      let channel = open_out_bin sandbox in
      output_string channel "#!/bin/sh\nexit 0\n";
      close_out channel;
      Unix.chmod sandbox 0o755;
      let names =
        [ "BOILERPLATE_SANDBOX"; "BOILERPLATE_PROJECT_DIR";
          "BOILERPLATE_PROJECT_READ_ONLY";
          "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS";
          "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS";
          "BOILERPLATE_SANDBOX_PATH_PREPEND";
          "BOILERPLATE_DOCS_DIR"; "BOILERPLATE_TOOL_TIMEOUT" ]
      in
      let previous = List.map (fun name -> name, Sys.getenv_opt name) names in
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (fun (name, value) ->
              Unix.putenv name (match value with Some value -> value | None -> ""))
            previous)
        (fun () ->
          Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
          List.iter
            (fun name -> Unix.putenv name "")
            [ "BOILERPLATE_PROJECT_DIR"; "BOILERPLATE_PROJECT_READ_ONLY";
              "BOILERPLATE_DOCS_DIR" ];
          Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" "30";
          let json paths =
            Yojson.Basic.to_string (`List (List.map (fun path -> `String path) paths))
          in
          let run ~read_only ~read_write ~prepend =
            Unix.putenv "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" (json read_only);
            Unix.putenv "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" (json read_write);
            Unix.putenv "BOILERPLATE_SANDBOX_PATH_PREPEND" (json prepend);
            Sandbox.execute ~session_dir ~id:"demo" ~argv:["/bin/true"]
          in
          let expect_error fragment result =
            match result with
            | Error error ->
              if not (contains error fragment) then
                failwith
                  (Printf.sprintf "expected error containing %S, got %S" fragment
                     error)
            | Ok _ -> failwith ("invalid mount accepted: " ^ fragment)
          in
          let expect_success result =
            match result with
            | Ok output -> assert (output.Sandbox.exit_code = 0)
            | Error error -> failwith error
          in
          expect_success (run ~read_only:["/"] ~read_write:[] ~prepend:[]);
          expect_success (run ~read_only:[ro] ~read_write:[ro] ~prepend:[]);
          expect_error "not a configured mount"
            (run ~read_only:[] ~read_write:[] ~prepend:[ro]);
          let ro_evil = ro ^ "-evil" in
          Unix.mkdir ro_evil 0o755;
          expect_error "not a configured mount"
            (run ~read_only:[ro] ~read_write:[] ~prepend:[ro_evil]);
          assert
            (match run ~read_only:[ro] ~read_write:[rw] ~prepend:[ro] with
             | Ok output -> output.Sandbox.exit_code = 0
             | Error _ -> false);
          let docs = Filename.concat root "docs" in
          Unix.mkdir docs 0o755;
          let index = Filename.concat docs "index.md" in
          let channel = open_out_bin index in
          output_string channel "# Docs\n";
          close_out channel;
          Unix.putenv "BOILERPLATE_DOCS_DIR" docs;
          assert
            (match run ~read_only:[] ~read_write:[] ~prepend:[] with
             | Ok output -> output.Sandbox.exit_code = 0
             | Error _ -> false);
          expect_success (run ~read_only:[docs] ~read_write:[] ~prepend:[]);
          Unix.putenv "BOILERPLATE_DOCS_DIR" workspace;
          write_text (Filename.concat workspace "index.md") "# Workspace docs\n";
          expect_success (run ~read_only:[] ~read_write:[] ~prepend:[]);
          Unix.putenv "BOILERPLATE_DOCS_DIR" docs;
          Unix.mkdir (Filename.concat workspace Docs.mount_name) 0o755;
          expect_error "collides" (run ~read_only:[] ~read_write:[] ~prepend:[]);
          Unix.putenv "BOILERPLATE_DOCS_DIR" "";
          assert
            (match run ~read_only:[] ~read_write:[] ~prepend:[] with
             | Ok output -> output.Sandbox.exit_code = 0
             | Error _ -> false);
          Unix.rmdir (Filename.concat workspace Docs.mount_name)))

let test_secrets_mounts_are_read_only_and_visible () =
  let root = Filename.concat (Sys.getcwd ()) ".sandbox-secrets-test" in
  remove_tree root;
  Unix.mkdir root 0o755;
  Fun.protect
    ~finally:(fun () -> remove_tree root)
    (fun () ->
      let session_dir = Filename.concat root "sessions" in
      let workspace = Filename.concat session_dir "demo.workspace" in
      let read_only = Filename.concat root "ro" in
      let read_write = Filename.concat root "rw" in
      let secrets = Filename.concat root "secrets" in
      List.iter (fun path -> Unix.mkdir path 0o755)
        [session_dir; workspace; read_only; read_write; secrets];
      let sandbox = Filename.concat root "fake-sandbox" in
      write_text sandbox
        "#!/bin/sh\nprintf '%s\\n' \"$BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS\" > \"$SANDBOX_TEST_ROOT/ro.log\"\nprintf '%s\\n' \"$BOILERPLATE_SANDBOX_SECRETS_MOUNTS\" > \"$SANDBOX_TEST_ROOT/secrets.log\"\nprintf '%s\\n' \"$BOILERPLATE_SANDBOX_NETWORK\" > \"$SANDBOX_TEST_ROOT/network.log\"\nexit 0\n";
      Unix.chmod sandbox 0o755;
      let names =
        [ "BOILERPLATE_SANDBOX"; "BOILERPLATE_PROJECT_DIR";
          "BOILERPLATE_PROJECT_READ_ONLY";
          "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS";
          "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS";
          "BOILERPLATE_SANDBOX_SECRETS_MOUNTS";
          "BOILERPLATE_SANDBOX_PATH_PREPEND"; "BOILERPLATE_SANDBOX_NETWORK";
          "BOILERPLATE_DOCS_DIR"; "BOILERPLATE_TOOL_TIMEOUT";
          "SANDBOX_TEST_ROOT" ]
      in
      let previous = List.map (fun name -> name, Sys.getenv_opt name) names in
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (fun (name, value) ->
              Unix.putenv name (match value with Some value -> value | None -> ""))
            previous)
        (fun () ->
          List.iter (fun name -> Unix.putenv name "") names;
          Unix.putenv "SANDBOX_TEST_ROOT" root;
          Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
          Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" "30";
          Unix.putenv "BOILERPLATE_SANDBOX_NETWORK" "LAN";
          let json paths =
            Yojson.Basic.to_string (`List (List.map (fun path -> `String path) paths))
          in
          Unix.putenv "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" (json [read_only]);
          Unix.putenv "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" (json [read_write]);
          Unix.putenv "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" (json [secrets]);
          Unix.putenv "BOILERPLATE_SANDBOX_PATH_PREPEND" "[]";
          let output =
            match Sandbox.execute ~session_dir ~id:"demo" ~argv:["/bin/true"] with
            | Ok output -> output
            | Error error -> failwith error
          in
          assert (output.Sandbox.exit_code = 0);
          let ro_log = read_text (Filename.concat root "ro.log") in
          assert (contains ro_log (Unix.realpath read_only));
          assert (contains ro_log (Unix.realpath secrets));
          let secrets_log = read_text (Filename.concat root "secrets.log") in
          assert (contains secrets_log (Unix.realpath secrets));
          assert (not (contains secrets_log (Unix.realpath read_only)));
          assert (read_text (Filename.concat root "network.log") = "lan\n");
          let mounts =
            match Sandbox.visible_mounts ~session_dir () with
            | Ok mounts -> mounts
            | Error error -> failwith error
          in
          assert
            (List.exists
               (fun mount ->
                 mount.Sandbox.path = Unix.realpath secrets
                 && mount.Sandbox.kind = "secrets"
                 && mount.Sandbox.access = "read-only")
               mounts);
          Unix.putenv "BOILERPLATE_SANDBOX_PATH_PREPEND"
            (json ["/definitely/missing/path-prepend"]);
          (match Sandbox.visible_mounts ~session_dir () with
           | Error error -> assert (contains error "path_prepend")
           | Ok _ -> failwith "invalid path_prepend was visible as valid");
          Unix.putenv "BOILERPLATE_SANDBOX_PATH_PREPEND" "[]";
          Unix.putenv "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" (json [read_only]);
          match Sandbox.execute ~session_dir ~id:"demo" ~argv:["/bin/true"] with
          | Ok output -> assert (output.Sandbox.exit_code = 0)
          | Error error -> failwith error))

let test_runtime_visibility_allows_session_mount () =
  let root = Filename.concat (Sys.getcwd ()) ".sandbox-visibility-test" in
  remove_tree root;
  Unix.mkdir root 0o755;
  let session_dir = Filename.concat root "sessions" in
  let mount_dir = Filename.concat session_dir "mount" in
  Unix.mkdir session_dir 0o755;
  Unix.mkdir mount_dir 0o755;
  let relative = Filename.concat (Filename.basename root) "sessions" in
  let names =
    [ "BOILERPLATE_PROJECT_DIR"; "BOILERPLATE_PROJECT_READ_ONLY";
      "BOILERPLATE_DOCS_DIR"; "BOILERPLATE_SKILLS";
      "BOILERPLATE_SANDBOX_NETWORK";
      "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS";
      "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS";
      "BOILERPLATE_SANDBOX_SECRETS_MOUNTS";
      "BOILERPLATE_SANDBOX_PATH_PREPEND";
      "BOILERPLATE_RERANK_URL"; "BOILERPLATE_RERANK_MODEL";
      "BOILERPLATE_RERANK_API_KEY"; "BOILERPLATE_RERANK_FORMAT";
      "BOILERPLATE_RERANK_TIMEOUT" ]
  in
  let previous = List.map (fun name -> name, Sys.getenv_opt name) names in
  Fun.protect
    ~finally:(fun () ->
      remove_tree root;
      List.iter
        (fun (name, value) ->
          Unix.putenv name (match value with Some value -> value | None -> ""))
        previous)
    (fun () ->
      List.iter (fun name -> Unix.putenv name "") names;
      Unix.putenv "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS"
        (Yojson.Basic.to_string (`List [`String mount_dir]));
      let snapshot = Runtime_visibility.status ~session_dir:relative () in
      let json = Runtime_visibility.json snapshot in
      let fields =
        match json with `Assoc fields -> fields | _ -> failwith "status not an object"
      in
      assert (List.assoc_opt "valid" fields = Some (`Bool true));
      assert (List.assoc_opt "error" fields = Some `Null);
      let loaded =
        match Prompt_runtime.load_detailed ~session_dir:relative () with
        | Ok loaded -> loaded
        | Error error -> failwith error
      in
      assert (contains loaded.Prompt_runtime.prompt (Unix.realpath mount_dir));
      assert (not (contains loaded.Prompt_runtime.prompt "Runtime error:")))

let test_env_file_forwarding () =
  let root = Filename.concat (Sys.getcwd ()) ".sandbox-env-forward-test" in
  remove_tree root;
  Unix.mkdir root 0o755;
  Fun.protect
    ~finally:(fun () -> remove_tree root)
    (fun () ->
      let session_dir = Filename.concat root "sessions" in
      let workspace = Filename.concat session_dir "demo.workspace" in
      List.iter (fun path -> Unix.mkdir path 0o755) [session_dir; workspace];
      let env_file = Filename.concat root "sandbox.env" in
      write_text env_file "FROM_ENV_FILE=yes\n";
      let log = Filename.concat root "wrapper-env.log" in
      let sandbox = Filename.concat root "fake-sandbox" in
      write_text sandbox
        "#!/bin/sh\nprintf '%s\\n' \"$BOILERPLATE_SANDBOX_ENV_FILE\" > \"$SANDBOX_TEST_LOG\"\nexit 0\n";
      Unix.chmod sandbox 0o755;
      let names =
        [ "BOILERPLATE_SANDBOX"; "BOILERPLATE_PROJECT_DIR";
          "BOILERPLATE_PROJECT_READ_ONLY"; "BOILERPLATE_DOCS_DIR";
          "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS";
          "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS";
          "BOILERPLATE_SANDBOX_SECRETS_MOUNTS";
          "BOILERPLATE_SANDBOX_PATH_PREPEND";
          "BOILERPLATE_SANDBOX_NETWORK"; "BOILERPLATE_TOOL_TIMEOUT";
          "BOILERPLATE_SANDBOX_ENV_FILE"; "SANDBOX_TEST_LOG" ]
      in
      let previous = List.map (fun name -> name, Sys.getenv_opt name) names in
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (fun (name, value) ->
              Unix.putenv name (match value with Some value -> value | None -> ""))
            previous)
        (fun () ->
          List.iter (fun name -> Unix.putenv name "") names;
          Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
          Unix.putenv "BOILERPLATE_SANDBOX_NETWORK" "off";
          Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" "30";
          Unix.putenv "BOILERPLATE_SANDBOX_ENV_FILE" env_file;
          Unix.putenv "SANDBOX_TEST_LOG" log;
          let output =
            match Sandbox.execute ~session_dir ~id:"demo" ~argv:["/bin/true"] with
            | Ok output -> output
            | Error error -> failwith error
          in
          assert (output.Sandbox.exit_code = 0);
          assert (read_text log = env_file ^ "\n");
          Unix.putenv "BOILERPLATE_SANDBOX_ENV_FILE" "";
          let output =
            match Sandbox.execute ~session_dir ~id:"demo" ~argv:["/bin/true"] with
            | Ok output -> output
            | Error error -> failwith error
          in
          assert (output.Sandbox.exit_code = 0);
          assert (read_text log = "\n")))

let () =
  test_env_file_forwarding ();
  test_runtime_visibility_allows_session_mount ();
  test_secrets_mounts_are_read_only_and_visible ();
  test_mount_structural_validation ();
  test_default_capability_uses_execute ();
  test_tool_execute_delegates_to_default_capability ();
  test_tool_output_limit_matches_sandbox ();
  test_custom_capability_returns_ok_verbatim ();
  test_custom_capability_returns_error_verbatim ();
  print_endline "test_sandbox: ok"
