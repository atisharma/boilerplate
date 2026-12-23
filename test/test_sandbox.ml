module Sandbox = Ocaml_agent.Sandbox
module Tool = Ocaml_agent.Tool

let missing_session_dir () =
  let path = Filename.temp_file "ocaml-agent-sandbox" "" in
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

let rec remove_tree path =
  try
    if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
      Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path
  with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let test_mount_policy_validation () =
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
        [ "OCAML_AGENT_SANDBOX"; "OCAML_AGENT_PROJECT_DIR";
          "OCAML_AGENT_PROJECT_READ_ONLY"; "OCAML_AGENT_PROJECT_DEFAULT";
          "OCAML_AGENT_SANDBOX_READ_ONLY_MOUNTS";
          "OCAML_AGENT_SANDBOX_READ_WRITE_MOUNTS";
          "OCAML_AGENT_SANDBOX_PATH_PREPEND";
          "OCAML_AGENT_TOOL_TIMEOUT" ]
      in
      let previous = List.map (fun name -> name, Sys.getenv_opt name) names in
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (fun (name, value) ->
              Unix.putenv name (match value with Some value -> value | None -> ""))
            previous)
        (fun () ->
          Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
          List.iter
            (fun name -> Unix.putenv name "")
            [ "OCAML_AGENT_PROJECT_DIR"; "OCAML_AGENT_PROJECT_READ_ONLY";
              "OCAML_AGENT_PROJECT_DEFAULT" ];
          Unix.putenv "OCAML_AGENT_TOOL_TIMEOUT" "30";
          let json paths =
            Yojson.Basic.to_string (`List (List.map (fun path -> `String path) paths))
          in
          let run ~read_only ~read_write ~prepend =
            Unix.putenv "OCAML_AGENT_SANDBOX_READ_ONLY_MOUNTS" (json read_only);
            Unix.putenv "OCAML_AGENT_SANDBOX_READ_WRITE_MOUNTS" (json read_write);
            Unix.putenv "OCAML_AGENT_SANDBOX_PATH_PREPEND" (json prepend);
            Sandbox.execute ~session_dir ~id:"demo" ~argv:["/bin/true"]
          in
          let expect_error fragment result =
            match result with
            | Error error ->
              if not (contains error fragment) then
                failwith
                  (Printf.sprintf "expected error containing %S, got %S" fragment
                     error)
            | Ok _ -> failwith ("invalid mount policy accepted: " ^ fragment)
          in
          expect_error "must not mount /"
            (run ~read_only:["/"] ~read_write:[] ~prepend:[]);
          expect_error "overlap"
            (run ~read_only:[ro] ~read_write:[ro] ~prepend:[]);
          expect_error "not a configured mount"
            (run ~read_only:[] ~read_write:[] ~prepend:[ro]);
          assert
            (match run ~read_only:[ro] ~read_write:[rw] ~prepend:[ro] with
             | Ok output -> output.Sandbox.exit_code = 0
             | Error _ -> false)))

let () =
  test_mount_policy_validation ();
  test_default_capability_uses_execute ();
  test_tool_execute_delegates_to_default_capability ();
  test_tool_output_limit_matches_sandbox ();
  test_custom_capability_returns_ok_verbatim ();
  test_custom_capability_returns_error_verbatim ();
  print_endline "test_sandbox: ok"
