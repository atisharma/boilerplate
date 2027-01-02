let main_exe () =
  Unix.realpath (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")

let known_commands = Boilerplate.Cli_commands.known_commands

module Content = Boilerplate.Content
module Session = Boilerplate.Session
module Util = Boilerplate.Util

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let read_all channel =
  let buffer = Buffer.create 4096 in
  let rec loop () =
    match input_line channel with
    | line ->
      Buffer.add_string buffer line;
      Buffer.add_char buffer '\n';
      loop ()
    | exception End_of_file -> Buffer.contents buffer
  in
  loop ()

let environment directory additional_overrides =
  let overrides =
    [ "BOILERPLATE_CONFIG", Filename.concat directory "missing-config.toml";
      "BOILERPLATE_SESSION_DIR", directory;
      "BOILERPLATE_SEARCH_CACHE", Filename.concat directory "search-cache";
      "SEARCH_STATS_PATH", Filename.concat directory "search-stats.jsonl";
      "BOILERPLATE_SEARCH_URL", "http://127.0.0.1:9";
      "BOILERPLATE_SEARCH_COMMAND", "[\"/bin/false\"]";
      "CURL", "/bin/false"; "MOJEEK_API_KEY", ""; "KAGI_API_KEY", "";
      "NO_COLOR", "1" ] @ additional_overrides
  in
  let prefixes = List.map (fun (name, _) -> name ^ "=") overrides in
  let filtered =
    Array.to_list (Unix.environment ())
    |> List.filter (fun entry ->
           not (List.exists (fun prefix -> String.starts_with ~prefix entry) prefixes))
  in
  Array.of_list
    (filtered @ List.map (fun (name, value) -> name ^ "=" ^ value) overrides)

let run ?(additional_overrides = []) directory arguments =
  let executable = main_exe () in
  let argv = Array.append [| executable |] (Array.of_list arguments) in
  let stdout_channel, stdin_channel, stderr_channel =
    Unix.open_process_args_full executable argv
      (environment directory additional_overrides)
  in
  close_out stdin_channel;
  let stdout = read_all stdout_channel in
  let stderr = read_all stderr_channel in
  let status = Unix.close_process_full (stdout_channel, stdin_channel, stderr_channel) in
  let exit_code =
    match status with
    | Unix.WEXITED code -> code
    | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> -1
  in
  exit_code, stdout, stderr

let assert_help ?(additional_overrides = []) directory arguments =
  let code, stdout, stderr = run ~additional_overrides directory arguments in
  if code <> 0 || not (contains stdout "usage: boilerplate") then
    failwith
      (Printf.sprintf "expected help for %s; exit=%d stdout=%S stderr=%S"
         (String.concat " " arguments) code stdout stderr)

let assert_usage_contains directory fragment =
  let code, stdout, stderr = run directory [ "--help" ] in
  if code <> 0 || not (contains stdout fragment) then
    failwith
      (Printf.sprintf "expected help containing %S; exit=%d stdout=%S stderr=%S"
         fragment code stdout stderr)

let assert_usage_error directory arguments fragment =
  let code, _, stderr = run directory arguments in
  if code <> 2 || not (contains stderr fragment) then
    failwith
      (Printf.sprintf "expected usage error containing %S for %s; exit=%d stderr=%S"
         fragment (String.concat " " arguments) code stderr)

let assert_missing_value directory arguments option =
  assert_usage_error directory arguments ("option '" ^ option ^ "' needs an argument")

let assert_config_error directory arguments =
  let code, _, stderr = run directory arguments in
  let missing_config = Filename.concat directory "missing-config.toml" in
  if code <> 1 || not (contains stderr missing_config) then
    failwith
      (Printf.sprintf "expected configuration loading for %s; exit=%d stderr=%S"
         (String.concat " " arguments) code stderr)

let assert_config_path_error directory arguments path =
  let code, _, stderr = run directory arguments in
  if code <> 1 || not (contains stderr path) then
    failwith
      (Printf.sprintf "expected configuration path %S for %s; exit=%d stderr=%S"
         path (String.concat " " arguments) code stderr)

let test_global_help_flags directory =
  List.iter
    (fun arguments -> assert_help directory arguments)
    [ [ "--help" ]; [ "-h" ]; [ "--help"; "run" ]; [ "-h"; "run" ];
      [ "run"; "--help" ]; [ "run"; "-h" ] ]

let test_help_flags directory =
  List.iter
    (fun command ->
      List.iter
        (fun flag ->
          assert_help directory [ command; flag ];
          assert_help directory [ command; "payload"; flag ])
        [ "--help"; "-h" ])
    known_commands

let test_help_formats directory =
  List.iter
    (fun format ->
      assert_help directory [ format ];
      List.iter
        (fun command ->
          assert_help directory [ command; format ];
          assert_help directory [ command; "payload"; format ])
        known_commands)
    [ "--help=plain"; "--help=auto"; "--help=pager" ]

let test_usage_lists_command_flags directory =
  List.iter
    (fun option -> assert_usage_contains directory option)
    [ "--stream"; "--context"; "--delete" ]

let test_global_values_after_session_id directory =
  List.iter
    (fun option -> assert_missing_value directory [ "run"; "id"; option ] option)
    [ "--config"; "--session-dir"; "--project"; "--project-read-only";
      "--network"; "--secrets-mount" ];
  let path = Filename.concat directory "after-id-missing.toml" in
  assert_config_path_error directory
    [ "run"; "id"; "--config"; path; "hello" ] path

let test_command_flags_after_session_id directory =
  assert_usage_error directory
    [ "run-tools"; "id"; "--stream"; "--stream" ]
    "cannot be repeated"

let test_invalid_options_after_session_id directory =
  assert_usage_error directory [ "run"; "id"; "--stream"; "hello" ] "--stream";
  assert_usage_error directory [ "run"; "id"; "--unknown"; "hello" ] "--unknown"

let test_delimiter_before_command_is_rejected directory =
  assert_usage_error directory
    [ "--"; "run"; "id"; "--stream"; "hello" ]
    "-- must appear after the command";
  assert_usage_error directory
    [ "--provider-model"; "foo"; "--"; "run"; "id"; "hello" ]
    "-- must appear after the command"

let test_flag_is_not_a_value directory =
  List.iter
    (fun (arguments, option) -> assert_missing_value directory arguments option)
    [ ([ "run"; "id"; "--provider-model"; "--unknown" ], "--provider-model");
      ([ "run"; "id"; "--id"; "-h" ], "--id");
      ([ "run-tools"; "id"; "--id"; "-h" ], "--id");
      ([ "rpc-client"; "--id"; "--unknown"; "payload" ], "--id");
      ([ "append"; "id"; "user"; "--provider-model"; "-h" ], "--provider-model");
      ([ "compact-auto"; "id"; "--provider-model"; "-1" ], "--provider-model") ]

let test_explicit_delimiter_preserves_help_payload directory =
  List.iter
    (fun command ->
      List.iter
        (fun flag -> assert_config_error directory [ command; "payload"; "--"; flag ])
        [ "--help"; "-h"; "--help=plain"; "--help=auto"; "--help=pager" ])
    [ "rpc-client"; "search"; "web-search" ]

let test_equals_form_accepts_dash_leading_value directory =
  assert_config_error directory [ "run"; "id"; "--provider-model=--stream" ];
  assert_usage_error directory
    [ "run"; "id"; "--profile=--stream"; "hello" ]
    "invalid profile name --stream"

let test_bare_dash_is_a_value directory =
  assert_config_error directory [ "run"; "id"; "--provider-model"; "-" ];
  assert_usage_error directory [ "run"; "id"; "--profile=-"; "hello" ]
    "invalid profile name -"

let test_bare_dash_session_id_for_model_options directory =
  assert_config_error directory [ "run"; "-"; "hello"; "--literal" ]

let test_duplicate_command_options directory =
  assert_usage_error directory
    [ "run"; "--provider-model"; "a"; "--provider-model"; "b" ]
    "cannot be repeated"

let test_option_errors_have_usage_exit_code directory =
  assert_usage_error directory [ "run"; "--thinking"; "invalid" ] "thinking must be";
  assert_usage_error directory [ "run"; "--thinking" ] "needs an argument"

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-cli-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write_text path text =
  match Util.write_text path text with
  | Ok () -> ()
  | Error error -> failwith error

let read_text path =
  match Util.read_text path with
  | Ok text -> text
  | Error error -> failwith error

let test_tui_resume_flags directory =
  let config = Filename.concat directory "resume-empty.toml" in
  write_text config "";
  List.iter
    (fun flag ->
      let code, _, stderr =
        run directory [ "--config"; config; "tui"; flag ]
      in
      if code <> 1 || not (contains stderr "tui requires a TTY") then
        failwith
          (Printf.sprintf "expected %s to reach the TTY check; exit=%d stderr=%S"
             flag code stderr))
    [ "--resume"; "-r" ]

let test_resume_flag_is_tui_only directory =
  assert_usage_error directory [ "terminal"; "--resume" ]
    "invalid option --resume for terminal"

let test_help_does_not_invoke_pager directory =
  let pager = Filename.concat directory "fake-pager" in
  let pager_log = Filename.concat directory "pager.log" in
  write_text pager
    "#!/bin/sh\nprintf 'called\\n' >> \"$PAGER_LOG\"\ncat >/dev/null\n";
  Unix.chmod pager 0o755;
  let overrides =
    [ "TERM", "xterm"; "PAGER", pager; "PAGER_LOG", pager_log ]
  in
  List.iter
    (fun arguments ->
      assert_help ~additional_overrides:overrides directory arguments)
    [ [ "--help" ]; [ "--help=auto" ]; [ "--help=pager" ];
      [ "search"; "hello"; "--help" ];
      [ "search"; "hello"; "--help=auto" ];
      [ "search"; "hello"; "--help=pager" ] ];
  if Sys.file_exists pager_log then failwith "help invoked PAGER"

let assert_success directory arguments =
  let code, stdout, stderr = run directory arguments in
  if code <> 0 then
    failwith
      (Printf.sprintf "expected success for %s; exit=%d stdout=%S stderr=%S"
         (String.concat " " arguments) code stdout stderr)

let test_session_dir_value_is_observed () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "empty.toml" in
      write_text config "";
      let sessions = Filename.concat directory "selected-sessions" in
      Unix.mkdir sessions 0o755;
      assert_success directory
        [ "--config"; config; "--session-dir"; sessions; "new"; "selected" ];
      let selected = Filename.concat sessions "selected.jsonl" in
      let default = Filename.concat directory "selected.jsonl" in
      if not (Sys.file_exists selected) || Sys.file_exists default then
        failwith "the parsed --session-dir value was not used")

let latest_entry directory id =
  let path = Filename.concat directory (id ^ ".jsonl") in
  match Session.read_file path with
  | Error error -> failwith error
  | Ok session -> (
    match List.rev session.Session.entries with
    | entry :: _ -> entry
    | [] -> failwith "session has no entries")

let latest_entry_id directory id =
  match Util.field "id" (Session.json (latest_entry directory id)) with
  | Some (`String value) -> value
  | _ -> failwith "latest session entry has no id"

let latest_message_text directory id =
  match Util.field "message" (Session.json (latest_entry directory id)) with
  | Some message -> (
    match Content.text message with
    | Ok text -> text
    | Error error -> failwith error)
  | None -> failwith "latest session entry has no message"

let test_explicit_delimiter_preserves_payload () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "empty.toml" in
      write_text config "";
      let id = "delimiter" in
      assert_success directory [ "--config"; config; "new"; id ];
      List.iter
        (fun (words, expected) ->
          assert_success directory
            ([ "--config"; config; "append"; id; "user" ] @ words);
          let actual = latest_message_text directory id in
          if actual <> expected then
            failwith
              (Printf.sprintf "expected payload %S; got %S" expected actual))
        [ ([ "hello"; "--"; "--help" ], "hello --help");
          ([ "--"; "--help" ], "--help");
          ([ "hello"; "--"; "-h" ], "hello -h");
          ([ "hello"; "--"; "--help=auto" ], "hello --help=auto");
          ([ "--"; "--help=pager" ], "--help=pager") ];
      let code, stdout, stderr =
        run directory [ "--config"; config; "search"; "hello"; "--"; "--help" ]
      in
      if code <> 0 || not (contains stdout "hello --help") then
        failwith
          (Printf.sprintf "expected search payload %S; exit=%d stdout=%S stderr=%S"
             "hello --help" code stdout stderr))

let test_context_edit_payloads () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "empty.toml" in
      write_text config "";
      let id = "edit-payload" in
      assert_success directory [ "--config"; config; "new"; id ];
      assert_success directory
        [ "--config"; config; "append"; id; "user"; "original" ];
      let target = latest_entry_id directory id in
      let replacement = Filename.concat directory "replacement.json" in
      write_text replacement "{\"content\":\"edited\"}\n";
      assert_success directory
        [ "--config"; config; "context-edit"; id; target; replacement ];
      (match Util.field "replacement" (Session.json (latest_entry directory id)) with
       | Some (`Assoc fields) ->
         if List.assoc_opt "content" fields <> Some (`String "edited") then
           failwith "replacement payload was not parsed"
       | _ -> failwith "context edit has no replacement object");
      assert_success directory
        [ "--config"; config; "context-edit"; id; target; "--delete" ];
      match Util.field "replacement" (Session.json (latest_entry directory id)) with
      | Some `Null -> ()
      | _ -> failwith "delete did not persist a null replacement")

let test_delete_rejects_replacement_file () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "empty.toml" in
      write_text config "";
      let id = "edit-delete" in
      assert_success directory [ "--config"; config; "new"; id ];
      assert_success directory
        [ "--config"; config; "append"; id; "user"; "original" ];
      let target = latest_entry_id directory id in
      let replacement = Filename.concat directory "replacement.json" in
      write_text replacement "{\"content\":\"edited\"}\n";
      let session_path = Filename.concat directory (id ^ ".jsonl") in
      let before = read_text session_path in
      assert_usage_error directory
        [ "--config"; config; "context-edit"; id; target; replacement; "--delete" ]
        "--delete cannot be used with a replacement file";
      if read_text session_path <> before then
        failwith "invalid context edit changed the session")

let test_bare_dash_session_id_for_positionals () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "empty.toml" in
      write_text config "";
      assert_success directory [ "--config"; config; "new"; "-" ];
      List.iter
        (fun (arguments, expected) ->
          assert_success directory ([ "--config"; config ] @ arguments);
          let actual = latest_message_text directory "-" in
          if actual <> expected then
            failwith
              (Printf.sprintf "expected payload %S; got %S" expected actual))
        [ ([ "continue"; "-"; "--literal" ], "--literal");
          ([ "append"; "-"; "user"; "-payload" ], "-payload") ])

let () =
  test_explicit_delimiter_preserves_payload ();
  test_bare_dash_session_id_for_positionals ();
  with_temp_dir (fun directory ->
      test_global_help_flags directory;
      test_help_flags directory;
      test_help_formats directory;
      test_help_does_not_invoke_pager directory;
      test_command_flags_after_session_id directory;
      test_invalid_options_after_session_id directory;
      test_delimiter_before_command_is_rejected directory;
      test_global_values_after_session_id directory;
      test_usage_lists_command_flags directory;
      test_explicit_delimiter_preserves_help_payload directory;
      test_flag_is_not_a_value directory;
      test_equals_form_accepts_dash_leading_value directory;
      test_bare_dash_is_a_value directory;
      test_bare_dash_session_id_for_model_options directory;
      test_duplicate_command_options directory;
      test_option_errors_have_usage_exit_code directory;
      test_tui_resume_flags directory;
      test_resume_flag_is_tui_only directory);
  test_session_dir_value_is_observed ();
  test_context_edit_payloads ();
  test_delete_rejects_replacement_file ();
  print_endline "test_cli: ok"
