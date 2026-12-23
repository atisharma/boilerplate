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

let () =
  test_default_capability_uses_execute ();
  test_tool_execute_delegates_to_default_capability ();
  test_tool_output_limit_matches_sandbox ();
  test_custom_capability_returns_ok_verbatim ();
  test_custom_capability_returns_error_verbatim ();
  print_endline "test_sandbox: ok"
