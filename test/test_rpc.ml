module Store = Boilerplate.Store
module Rpc = Boilerplate.Rpc
module Runner = Boilerplate.Runner
module Context = Boilerplate.Context
module Session = Boilerplate.Session
module Model = Boilerplate.Model
module Model_profile = Boilerplate.Model_profile
module Tool = Boilerplate.Tool
module Tools = Boilerplate.Tools
module Search_store = Boilerplate.Search_store
module Util = Boilerplate.Util
module Version = Boilerplate.Version
module Usage_report = Boilerplate.Usage_report

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-rpc-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let read_all channel =
  let buffer = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  Buffer.contents buffer

let run_commands_sequentially server_out server_in commands =
  let captured = Buffer.create 4096 in
  let is_prompt command =
    try
      match Util.field "type" (Yojson.Basic.from_string command) with
      | Some (`String "prompt") -> true
      | _ -> false
    with Yojson.Json_error _ -> false
  in
  let rec read_prompt_events () =
    let line = input_line server_out in
    Buffer.add_string captured line;
    Buffer.add_char captured '\n';
    let record = Yojson.Basic.from_string line in
    let finished =
      match Util.field "type" record with
      | Some (`String "agent_settled") -> true
      | Some (`String "response") -> (
        match Util.field "command" record, Util.field "success" record with
        | Some (`String "prompt"), Some (`Bool false) -> true
        | _ -> false)
      | _ -> false
    in
    if not finished then read_prompt_events ()
  in
  List.iter
    (fun command ->
      output_string server_in command;
      output_char server_in '\n';
      flush server_in;
      if is_prompt command then read_prompt_events ())
    commands;
  close_out server_in;
  Buffer.add_string captured (read_all server_out);
  Buffer.contents captured

let read_all_exact channel =
  let buffer = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec drain () =
    let count = input channel chunk 0 (Bytes.length chunk) in
    if count = 0 then Buffer.contents buffer
    else (
      Buffer.add_subbytes buffer chunk 0 count;
      drain ())
  in
  drain ()

let read_file path =
  let channel = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in channel) (fun () -> read_all channel)

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let index_of text fragment =
  let length = String.length fragment in
  let rec loop index =
    if index + length > String.length text then -1
    else if String.sub text index length = fragment then index
    else loop (index + 1)
  in
  loop 0

let occurrences text fragment =
  let length = String.length fragment in
  let rec loop index count =
    if index + length > String.length text then count
    else if String.sub text index length = fragment then loop (index + 1) (count + 1)
    else loop (index + 1) count
  in
  loop 0 0

let test_rpc_process () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"rpc reply\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      let _ = ok (Store.create ~session_dir:directory ~id:"rpc" ~cwd:"/tmp/work") in
      let _ =
        ok
          (Store.append_message ~session_dir:directory ~id:"rpc" ~role:"user" ~text:"before")
      in
      let _ =
        ok
          (Store.append_tool_call ~session_dir:directory ~id:"rpc" ~text:"search"
             ~calls:["call", "web_search", `Assoc []])
      in
      let _ =
        ok
          (Store.append_tool_result_with_details_unlocked ~session_dir:directory ~id:"rpc"
             ~tool_call_id:"call" ~tool_name:"web_search" ~text:"result" ~is_error:false
             ~details:(Some (`Assoc ["responseId", `String "abc"])))
      in
      let main_exe =
        Unix.realpath
          (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")
      in
      let arguments =
        [| main_exe; "rpc"; "--session-dir"; directory; "--id"; "rpc";
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full main_exe arguments (Unix.environment ())
      in
      output_string server_in "{\"id\":\"1\",\"type\":\"get_state\"}\n";
      output_string server_in "{\"id\":\"2\",\"type\":\"prompt\",\"message\":\"hello\"}\n";
      output_string server_in "{\"id\":\"3\",\"type\":\"get_messages\"}\n";
      flush server_in;
      close_out server_in;
      let output = read_all server_out in
      let errors = read_all server_err in
      ignore (Unix.close_process_full (server_out, server_in, server_err));
      assert (contains output "get_state");
      assert (contains output "rpc reply");
      assert (contains output "agent_settled");
      assert (contains output "get_messages");
      assert (contains output "\"details\"");
      assert (contains output "\"responseId\":\"abc\"");
      assert (errors = "");
      Unix.putenv "BOILERPLATE_BIN" main_exe;
      let client_output =
        ok
          (Rpc.client ~session_dir:directory ~id:"rpc"
             ~provider_model:"local/model-name" ~models_path:config
             ~prompt:"hello client")
      in
      assert (contains client_output "rpc reply");
      assert (contains client_output "agent_settled");
      let start_server id =
        let arguments =
          [| main_exe; "rpc"; "--session-dir"; directory; "--id"; id;
             "--provider-model"; "local/model-name";
             "--models-path"; config |]
        in
        Unix.open_process_args_full main_exe arguments (Unix.environment ())
      in
      let missing_out, missing_in, missing_err = start_server "missing" in
      output_string missing_in "{\"id\":\"x\",\"type\":\"prompt\",\"message\":\"hello\"}\n";
      close_out missing_in;
      let missing_output = read_all missing_out in
      let missing_errors = read_all missing_err in
      ignore (Unix.close_process_full (missing_out, missing_in, missing_err));
      assert (missing_errors = "");
      assert (contains missing_output "\"command\":\"prompt\",\"success\":true");
      assert (contains missing_output "\"aborted\":false");
      assert (Sys.file_exists (Store.session_path directory "missing"));
      assert (Sys.is_directory (Store.workspace_path directory "missing"));
      let client_output =
        ok
          (Rpc.client ~session_dir:directory ~id:"missing"
             ~provider_model:"local/model-name" ~models_path:config
             ~prompt:"hello")
      in
      assert (contains client_output "rpc reply");
      assert (contains client_output "agent_settled");
      let parse_out, parse_in, parse_err = start_server "rpc" in
      output_string parse_in "not json\n";
      output_string parse_in "{\"id\":\"1\",\"type\":\"get_state\"}\n";
      close_out parse_in;
      let parse_output = read_all parse_out in
      ignore (Unix.close_process_full (parse_out, parse_in, parse_err));
      assert (contains parse_output "\"command\":\"parse\",\"success\":false");
      assert (contains parse_output "\"command\":\"get_state\",\"success\":true"))

let test_tool_result_event () =
  let event =
    Yojson.Basic.to_string
      (Rpc.tool_result_event "call" "web_search"
         (Some (`Assoc ["responseId", `String "abc"])))
  in
  assert (contains event "\"type\":\"tool_result\"");
  assert (contains event "\"toolCallId\":\"call\"");
  assert (contains event "\"toolName\":\"web_search\"");
  assert (contains event "\"responseId\":\"abc\"");
  assert (not (contains event "\"summary\""));
  let with_summary =
    Yojson.Basic.to_string
      (Rpc.tool_result_event ~summary:"web_search query=\"OCaml JSONL\" (ok)"
         "call" "web_search"
         (Some (`Assoc ["responseId", `String "abc"])))
  in
  assert (contains with_summary "\"summary\"");
  assert (contains with_summary "web_search query=");
  assert (contains with_summary "(ok)");
  let without_details =
    Yojson.Basic.to_string (Rpc.tool_result_event "call" "web_search" None)
  in
  assert (not (contains without_details "\"details\""));
  assert (not (contains without_details "\"summary\""))

let test_live_status_events () =
  let start =
    Yojson.Basic.to_string
      (Rpc.tool_call_start_event ~started_at:123.5 "call-1" "shell"
         "shell \"printf hello\"")
  in
  assert (contains start "\"type\":\"tool_call_start\"");
  assert (contains start "\"toolCallId\":\"call-1\"");
  assert (contains start "\"toolName\":\"shell\"");
  assert (contains start "\"summary\":\"shell \\\"printf hello\\\"\"");
  assert (contains start "\"startedAt\":123.5");
  assert (not (contains start "(ok)"));
  let edit =
    Yojson.Basic.to_string
      (Rpc.tool_call_start_event ~started_at:123.5 "call-edit" "edit_file"
         "edit_file \"note.txt\"")
  in
  assert (not (contains edit "\"startedAt\":"));
  let count = Yojson.Basic.to_string (Rpc.subagent_count_event 3) in
  assert (contains count "\"type\":\"subagent_count\"");
  assert (contains count "\"active\":3")

let test_context_compacted_event () =
  let event =
    Rpc.context_compacted_event ~entry_id:"compact-1" ~keep_user_turns:2
      ~before_messages:9 ~after_messages:4
    |> Yojson.Basic.to_string
  in
  assert
    (event =
       "{\"type\":\"context_compacted\",\"entryId\":\"compact-1\",\"keepUserTurns\":2,\"beforeMessages\":9,\"afterMessages\":4}")

let test_rpc_tool_prompt () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nargs=\"$@\"\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncase \"$args\" in\n  *\"/search\"*)\n    printf '%s' '{\"results\":[{\"title\":\"Search result\",\"url\":\"https://example.com\",\"content\":\"search content\"}]}' > \"$out\"\n    ;;\n  *)\n    count=0\n    if [ -f \"$CURL_MODEL_COUNT\" ]; then count=$(cat \"$CURL_MODEL_COUNT\"); fi\n    count=$((count + 1))\n    printf '%s' \"$count\" > \"$CURL_MODEL_COUNT\"\n    if [ \"$count\" -eq 1 ]; then\n      if [ -n \"${CURL_TWO_CALLS:-}\" ]; then\n        printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"web_search\",\"arguments\":{\"query\":\"test\",\"provider\":\"searxng\"}}},{\"id\":\"call-2\",\"function\":{\"name\":\"web_search\",\"arguments\":{\"query\":\"test\",\"provider\":\"searxng\"}}}]}}]}' > \"$out\"\n      else\n        printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"web_search\",\"arguments\":{\"query\":\"test\",\"provider\":\"searxng\"}}}]}}]}' > \"$out\"\n      fi\n    else\n      printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"final reply\"}}]}' > \"$out\"\n    fi\n    ;;\nesac\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_MODEL_COUNT" (Filename.concat directory "model-count");
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search";
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      let _ = ok (Store.create ~session_dir:directory ~id:"rpc-tools" ~cwd:"/tmp/work") in
      let main_exe =
        Unix.realpath
          (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")
      in
      let arguments =
        [| main_exe; "rpc"; "--session-dir"; directory; "--id"; "rpc-tools";
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full main_exe arguments (Unix.environment ())
      in
      let output =
        run_commands_sequentially server_out server_in
          [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"search\"}";
            "{\"id\":\"2\",\"type\":\"get_messages\"}" ]
      in
      let errors = read_all server_err in
      ignore (Unix.close_process_full (server_out, server_in, server_err));
      assert (contains output "\"type\":\"tool_result\"");
      assert (contains output "\"type\":\"tool_call_start\"");
      assert (contains output "\"summary\":\"web_search \\\"test\\\"\"");
      assert (index_of output "\"type\":\"tool_call_start\""
              < index_of output "\"type\":\"tool_result\"");
      assert (contains output "\"toolCallId\":\"call-1\"");
      assert (contains output "\"responseId\"");
      assert
        (contains output
           "\"summary\":\"web_search \\\"test\\\" (ok)\"");
      assert (contains output "final reply");
      assert (contains output "get_messages");
      assert (index_of output "\"type\":\"tool_result\""
              < index_of output "\"type\":\"message_end\"");
      assert (errors = "");
      Unix.putenv "BOILERPLATE_SEARCH_URL" "file:///tmp/search";
      Unix.putenv "CURL_MODEL_COUNT" (Filename.concat directory "model-count-failure");
      let _ = ok (Store.create ~session_dir:directory ~id:"rpc-tools-failure" ~cwd:"/tmp/work") in
      let arguments =
        [| main_exe; "rpc"; "--session-dir"; directory; "--id"; "rpc-tools-failure";
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full main_exe arguments (Unix.environment ())
      in
      let failure_output =
        run_commands_sequentially server_out server_in
          [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"search\"}";
            "{\"id\":\"2\",\"type\":\"get_state\"}" ]
      in
      ignore (Unix.close_process_full (server_out, server_in, server_err));
      assert (contains failure_output "\"type\":\"tool_result\"");
      assert (contains failure_output "\"aborted\":false");
      assert (contains failure_output "\"type\":\"message_end\"");
      assert (contains failure_output "final reply");
      assert (contains failure_output "\"isStreaming\":false");
      assert (index_of failure_output "\"type\":\"tool_result\""
              < index_of failure_output "\"type\":\"agent_settled\"");
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search";
      Unix.putenv "CURL_TWO_CALLS" "1";
      Unix.putenv "CURL_MODEL_COUNT" (Filename.concat directory "model-count-multi");
      let _ = ok (Store.create ~session_dir:directory ~id:"rpc-tools-multi" ~cwd:"/tmp/work") in
      let arguments =
        [| main_exe; "rpc"; "--session-dir"; directory; "--id"; "rpc-tools-multi";
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full main_exe arguments (Unix.environment ())
      in
      output_string server_in "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"search\"}\n";
      flush server_in;
      close_out server_in;
      let multi_output = read_all server_out in
      let multi_errors = read_all server_err in
      ignore (Unix.close_process_full (server_out, server_in, server_err));
      assert (occurrences multi_output "\"type\":\"tool_result\"" = 2);
      assert (contains multi_output "\"toolCallId\":\"call-1\"");
      assert (contains multi_output "\"toolCallId\":\"call-2\"");
      assert (index_of multi_output "\"toolCallId\":\"call-1\""
              < index_of multi_output "\"toolCallId\":\"call-2\"");
      assert (contains multi_output "\"aborted\":false");
      assert (contains multi_output "final reply");
      assert (multi_errors = "");
      assert (index_of multi_output "\"type\":\"tool_result\""
              < index_of multi_output "\"type\":\"message_end\"");
      Unix.putenv "CURL_TWO_CALLS" ""
      )

let test_rpc_provider_model_slashes () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config "{}\n";
      let _ = ok (Store.create ~session_dir:directory ~id:"slashes" ~cwd:"/tmp/work") in
      let main_exe =
        Unix.realpath
          (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")
      in
      let arguments =
        [| main_exe; "rpc"; "--session-dir"; directory; "--id"; "slashes";
           "--provider-model"; "a/b/c"; "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full main_exe arguments (Unix.environment ())
      in
      output_string server_in "{\"id\":\"1\",\"type\":\"get_state\"}\n";
      flush server_in;
      close_out server_in;
      let output = read_all server_out in
      let errors = read_all server_err in
      ignore (Unix.close_process_full (server_out, server_in, server_err));
      assert (contains output "\"provider\":\"a\"");
      assert (contains output "\"modelId\":\"b/c\"");
      assert (errors = "");
      let arguments =
        [| main_exe; "rpc"; "--session-dir"; directory; "--id"; "slashes";
           "--provider-model"; "no-slash"; "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full main_exe arguments (Unix.environment ())
      in
      output_string server_in "{\"id\":\"1\",\"type\":\"get_state\"}\n";
      flush server_in;
      close_out server_in;
      let output = read_all server_out in
      let errors = read_all server_err in
      ignore (Unix.close_process_full (server_out, server_in, server_err));
      assert (contains output "\"provider\":\"unknown\"");
      assert (contains output "\"modelId\":\"unknown\"");
      assert (errors = ""))

let test_read_all_bounds_output () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "large.txt" in
      write path (String.make 1_100_000 'x');
      let channel = open_in_bin path in
      let output = Rpc.read_all channel in
      close_in channel;
      assert (String.length output <= 1_048_576 + String.length "\n[output truncated]");
      assert (contains output "[output truncated]"))

let main_exe () =
  Unix.realpath
    (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")

let read_line_deadline fd deadline =
  let buffer = Buffer.create 128 in
  let byte = Bytes.create 1 in
  let rec loop () =
    let remaining = deadline -. Unix.gettimeofday () in
    if remaining <= 0. then failwith "timed out waiting for RPC output";
    let ready, _, _ = Unix.select [fd] [] [] remaining in
    if ready = [] then failwith "timed out waiting for RPC output";
    let count = Unix.read fd byte 0 1 in
    if count = 0 then raise End_of_file;
    let character = Bytes.get byte 0 in
    if character = '\n' then Buffer.contents buffer
    else (
      Buffer.add_char buffer character;
      loop ())
  in
  loop ()

let wait_for_file path =
  let deadline = Unix.gettimeofday () +. 10. in
  let rec loop () =
    if Sys.file_exists path && Unix.((stat path).st_size > 0) then ()
    else if Unix.gettimeofday () >= deadline then
      failwith ("timed out waiting for file " ^ path)
    else (
      ignore (Unix.select [] [] [] 0.02);
      loop ())
  in
  loop ()

let read_pid_file path = int_of_string (String.trim (read_file path))

let rpc_process_is_live pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  if not (Sys.file_exists path) then false
  else
    let stat = read_file path in
    match String.rindex_opt stat ')' with
    | None -> true
    | Some close ->
      let rest =
        String.sub stat (close + 1) (String.length stat - close - 1)
        |> String.trim
      in
      rest = "" || (rest.[0] <> 'Z' && rest.[0] <> 'X' && rest.[0] <> 'x')

let assert_run_lock_released ~session_dir ~id =
  let path = Store.session_path session_dir id ^ ".lock" in
  let fd = Unix.openfile path [Unix.O_RDWR] 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      try
        Unix.lockf fd Unix.F_TLOCK 0;
        Unix.lockf fd Unix.F_ULOCK 0
      with Unix.Unix_error (error, _, _) ->
        failwith ("run lock is still held: " ^ Unix.error_message error))

let assert_clean_exit = function
  | Unix.WEXITED 0 -> ()
  | Unix.WEXITED code ->
    failwith (Printf.sprintf "rpc server exited with code %d" code)
  | Unix.WSIGNALED signal ->
    failwith (Printf.sprintf "rpc server terminated by signal %d" signal)
  | Unix.WSTOPPED signal ->
    failwith (Printf.sprintf "rpc server stopped by signal %d" signal)

let environment_with values =
  let prefixes = List.map (fun (name, _) -> name ^ "=") values in
  let base =
    Array.to_list (Unix.environment ())
    |> List.filter (fun entry ->
           not (List.exists (fun prefix -> String.starts_with ~prefix entry) prefixes))
  in
  let additions =
    List.filter_map
      (fun (name, value) ->
        match value with
        | Some value -> Some (name ^ "=" ^ value)
        | None -> None)
      values
  in
  Array.append (Array.of_list base) (Array.of_list additions)

let run_rpc_commands_with_provider_env ~env ~provider_model ~id ~directory ~config ~commands =
  let exe = main_exe () in
  let arguments =
    [| exe; "rpc"; "--session-dir"; directory; "--id"; id;
       "--provider-model"; provider_model;
       "--models-path"; config |]
  in
  let server_out, server_in, server_err =
    Unix.open_process_args_full exe arguments env
  in
  let output = run_commands_sequentially server_out server_in commands in
  let errors = read_all server_err in
  let status = Unix.close_process_full (server_out, server_in, server_err) in
  output, errors, status

let run_rpc_commands_with_provider ~provider_model ~id ~directory ~config ~commands =
  run_rpc_commands_with_provider_env ~env:(Unix.environment ())
    ~provider_model ~id ~directory ~config ~commands

let run_rpc_commands_with_env ~env ~id ~directory ~config ~commands =
  run_rpc_commands_with_provider_env ~env
    ~provider_model:"local/model-name" ~id ~directory ~config ~commands

let run_rpc_commands ~id ~directory ~config ~commands =
  run_rpc_commands_with_provider ~provider_model:"local/model-name"
    ~id ~directory ~config ~commands

let run_rpc_commands_with_profile_env ~env ~profile ~id ~directory ~config ~commands =
  let exe = main_exe () in
  let arguments =
    [| exe; "rpc"; "--session-dir"; directory; "--id"; id; "--profile"; profile;
       "--models-path"; config |]
  in
  let server_out, server_in, server_err =
    Unix.open_process_args_full exe arguments env
  in
  let output = run_commands_sequentially server_out server_in commands in
  let errors = read_all server_err in
  let status = Unix.close_process_full (server_out, server_in, server_err) in
  output, errors, status

let write_models_config directory =
  let config = Filename.concat directory "models.json" in
  write config
    "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
  config

let write_fake_curl directory response exit_code =
  let curl = Filename.concat directory "fake-curl" in
  write curl
    ("#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '"
     ^ response ^ "' > \"$out\"\nexit " ^ string_of_int exit_code ^ "\n");
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl

let ok_reply =
  "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok reply\"}}]}"

let test_rpc_subagents_empty () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"subagents" ~cwd:"/tmp/work") in
      let output, errors, status =
        run_rpc_commands ~id:"subagents" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_subagents\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"get_subagents\",\"success\":true");
      assert (contains output "\"children\":[]"))

let shell_true_response id =
  "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
  ^ "\"tool_calls\":[{\"id\":\"" ^ id ^ "\",\"function\":{\"name\":\"shell\","
  ^ "\"arguments\":{\"command\":\"true\"}}}]}}]}"

let write_sequence_curl directory responses =
  assert (responses <> []);
  let curl = Filename.concat directory "fake-curl" in
  let cases =
    String.concat ""
      (List.mapi
         (fun index response ->
           Printf.sprintf "  %d) printf '%%s' '%s' > \"$out\" ;;\n" (index + 1) response)
         responses)
  in
  write curl
    ("#!/bin/sh\nout=\ncount=0\n"
     ^ "if [ -f \"$CURL_CALL_COUNT\" ]; then count=$(cat \"$CURL_CALL_COUNT\"); fi\n"
     ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_CALL_COUNT\"\n"
     ^ "if [ -n \"$CURL_CORRUPT_ON\" ] && [ \"$count\" -eq \"$CURL_CORRUPT_ON\" ]; then\n"
     ^ "  printf 'not json\\n' > \"$CURL_CORRUPT_PATH\"\nfi\n"
     ^ "while [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
     ^ "case \"$count\" in\n" ^ cases
     ^ "  *) printf '%s' '" ^ List.hd (List.rev responses) ^ "' > \"$out\" ;;\nesac\n");
  Unix.chmod curl 0o755;
  curl

let test_rpc_timed_tool_call_events () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let response =
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":["
        ^ "{\"id\":\"call-shell\",\"function\":{\"name\":\"shell\",\"arguments\":{\"command\":\"true\"}}},"
        ^ "{\"id\":\"call-edit\",\"function\":{\"name\":\"edit_file\",\"arguments\":{\"path\":\"note.txt\",\"oldText\":\"old\",\"newText\":\"new\"}}}"
        ^ "]}}]}"
      in
      let curl = write_sequence_curl directory [response; ok_reply] in
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_CALL_COUNT" counter;
      Unix.putenv "BOILERPLATE_SANDBOX" fake_sandbox;
      let _ =
        ok (Store.create ~session_dir:directory ~id:"timed-events" ~cwd:"/tmp/work")
      in
      let output, errors, status =
        run_rpc_commands ~id:"timed-events" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}";
              "{\"id\":\"2\",\"type\":\"get_messages\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (occurrences output "\"type\":\"tool_call_start\"" = 2);
      assert (occurrences output "\"startedAt\":" = 1);
      assert (contains output "\"toolCallId\":\"call-shell\"");
      assert (contains output "\"toolCallId\":\"call-edit\"");
      assert (contains output "\"replaySummary\":\"shell \\\"true\\\" (ok ");
      assert (contains output "ok reply"))

let test_rpc_system_prompt_reaches_request_only () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let prompt = Filename.concat directory "system.md" in
      write prompt "rpc system marker";
      let request_log = Filename.concat directory "request.json" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\nrequest=\n"
         ^ "while [ $# -gt 0 ]; do\n"
         ^ "  case \"$1\" in\n"
         ^ "    --output) out=$2; shift 2 ;;\n"
         ^ "    --data-binary) request=$2; shift 2 ;;\n"
         ^ "    *) shift ;;\n"
         ^ "  esac\ndone\n"
         ^ "cp \"${request#@}\" \"$CURL_REQUEST_LOG\"\n"
         ^ "printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"rpc reply\"}}]}' > \"$out\"\n");
      Unix.chmod curl 0o755;
      let id = "rpc-system" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let env =
        environment_with
          [ ("CURL", Some curl);
            ("CURL_REQUEST_LOG", Some request_log);
            ("BOILERPLATE_SYSTEM_PROMPT_FILE", Some prompt) ]
      in
      let output, errors, status =
        run_rpc_commands_with_env ~env ~id ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
              "{\"id\":\"2\",\"type\":\"get_messages\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "rpc reply");
      assert (not (contains output "rpc system marker"));
      let request = Yojson.Basic.from_string (read_file request_log) in
      let messages =
        match request with
        | `Assoc fields -> (
          match List.assoc_opt "messages" fields with
          | Some (`List messages) -> messages
          | _ -> failwith "model request has no messages array")
        | _ -> failwith "model request is not an object"
      in
      assert
        (match List.hd messages with
         | `Assoc fields -> (
           match List.assoc_opt "role" fields, List.assoc_opt "content" fields with
           | Some (`String "system"), Some (`String content) ->
             contains content "rpc system marker"
             && contains content "## Environment"
           | _ -> false)
         | _ -> false);
      let session = ok (Store.read ~session_dir:directory ~id) in
      let durable = ok (Context.messages session) in
      assert (List.map (fun message -> message.Context.role) durable
              = ["user"; "assistant"]);
      assert
        (not
           (contains (read_file (Store.session_path directory id))
              "rpc system marker")))

let test_rpc_prompt_snapshot_survives_file_changes () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let prompt = Filename.concat directory "system.md" in
      write prompt "startup snapshot marker";
      let request_dir = Filename.concat directory "requests" in
      Unix.mkdir request_dir 0o755;
      let count_file = Filename.concat directory "curl-count" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\nrequest=\ncount=0\n"
         ^ "if [ -f \"$CURL_COUNT_FILE\" ]; then count=$(cat \"$CURL_COUNT_FILE\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_COUNT_FILE\"\n"
         ^ "while [ $# -gt 0 ]; do\n"
         ^ "  case \"$1\" in\n"
         ^ "    --output) out=$2; shift 2 ;;\n"
         ^ "    --data-binary) request=$2; shift 2 ;;\n"
         ^ "    *) shift ;;\n"
         ^ "  esac\ndone\n"
         ^ "cp \"${request#@}\" \"$CURL_REQUEST_DIR/request-$count.json\"\n"
         ^ "printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"snapshot reply\"}}]}' > \"$out\"\n");
      Unix.chmod curl 0o755;
      let id = "rpc-snapshot" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let env =
        environment_with
          [ ("CURL", Some curl);
            ("CURL_COUNT_FILE", Some count_file);
            ("CURL_REQUEST_DIR", Some request_dir);
            ("BOILERPLATE_SYSTEM_PROMPT_FILE", Some prompt) ]
      in
      let exe = main_exe () in
      let arguments =
        [| exe; "rpc"; "--session-dir"; directory; "--id"; id;
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments env
      in
      let rec read_until_settled channel acc =
        let line = input_line channel in
        let acc = line :: acc in
        if contains line "\"type\":\"agent_settled\"" then List.rev acc
        else read_until_settled channel acc
      in
      output_string server_in
        "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"first\"}\n";
      flush server_in;
      ignore (read_until_settled server_out []);
      write prompt "changed snapshot marker";
      output_string server_in
        "{\"id\":\"2\",\"type\":\"prompt\",\"message\":\"second\"}\n";
      flush server_in;
      ignore (read_until_settled server_out []);
      close_out server_in;
      ignore (read_all server_out);
      let errors = read_all server_err in
      let status = Unix.close_process_full (server_out, server_in, server_err) in
      assert_clean_exit status;
      assert (errors = "");
      let first = read_file (Filename.concat request_dir "request-1.json") in
      let second = read_file (Filename.concat request_dir "request-2.json") in
      assert (contains first "startup snapshot marker");
      assert (not (contains first "changed snapshot marker"));
      assert (contains second "startup snapshot marker");
      assert (not (contains second "changed snapshot marker")))

let test_rpc_serve_with_system_prompt_injection () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let request_log = Filename.concat directory "direct-request.json" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\nrequest=\n"
         ^ "while [ $# -gt 0 ]; do\n"
         ^ "  case \"$1\" in\n"
         ^ "    --output) out=$2; shift 2 ;;\n"
         ^ "    --data-binary) request=$2; shift 2 ;;\n"
         ^ "    *) shift ;;\n"
         ^ "  esac\ndone\n"
         ^ "cp \"${request#@}\" \"$CURL_REQUEST_LOG\"\n"
         ^ "printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"direct reply\"}}]}' > \"$out\"\n");
      Unix.chmod curl 0o755;
      let id = "rpc-direct-system" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let input_read, input_write = Unix.pipe () in
      let output_read, output_write = Unix.pipe () in
      match Unix.fork () with
      | 0 ->
        Unix.close input_write;
        Unix.close output_read;
        Unix.dup2 input_read Unix.stdin;
        Unix.dup2 output_write Unix.stdout;
        Unix.close input_read;
        Unix.close output_write;
        Unix.putenv "CURL" curl;
        Unix.putenv "CURL_REQUEST_LOG" request_log;
        (match
           Rpc.serve_with_system_prompt ~system_prompt:"direct serve marker"
             ~session_dir:directory ~id
             ~provider_model:"local/model-name" ~models_path:config
         with
         | Ok () -> Unix._exit 0
         | Error _ -> Unix._exit 1)
      | pid ->
        Unix.close input_read;
        Unix.close output_write;
        let input = Unix.out_channel_of_descr input_write in
        output_string input
          "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}\n";
        close_out input;
        let output = Unix.in_channel_of_descr output_read in
        let transcript = read_all output in
        close_in output;
        let _, status = Test_support.wait_for pid in
        assert_clean_exit status;
        assert (contains transcript "\"type\":\"agent_settled\"");
        let request = read_file request_log in
        assert (contains request "direct serve marker");
        assert (contains request "\"role\":\"system\""))

let test_rpc_prompt_load_failure_is_returned () =
  with_temp_dir (fun directory ->
      let missing = Filename.concat directory "missing-rpc-prompt.md" in
      Test_support.run_isolated (fun () ->
          Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" missing;
          match
            Rpc.serve ~session_dir:directory ~id:"prompt-load-failure"
              ~provider_model:"provider/model" ~models_path:"unused.json"
          with
          | Error error ->
            assert (contains error "missing-rpc-prompt.md");
            assert
              (not
                 (Sys.file_exists
                    (Store.session_path directory "prompt-load-failure")))
          | Ok () -> failwith "RPC server accepted a missing prompt file"))

let test_rpc_prompt_success_resets_streaming () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory ok_reply 0 in
      let _ = ok (Store.create ~session_dir:directory ~id:"reset-ok" ~cwd:"/tmp/work") in
      let output, errors, status =
        run_rpc_commands ~id:"reset-ok" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (occurrences output "\"type\":\"agent_settled\"" = 1);
      assert (contains output "\"aborted\":false");
      assert (contains output "\"command\":\"get_state\",\"success\":true");
      assert (contains output "\"isStreaming\":false");
      assert (index_of output "\"type\":\"agent_settled\""
              < index_of output "\"command\":\"get_state\""))

let test_rpc_prompt_streams_message_updates () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let stream_reply =
        "data: {\"choices\":[{\"delta\":{\"content\":\"Hel\"}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"content\":\"lo\"}}]}\n\n"
        ^ "data: [DONE]\n"
      in
      let _ = write_fake_curl directory stream_reply 0 in
      let _ = ok (Store.create ~session_dir:directory ~id:"stream-ok" ~cwd:"/tmp/work") in
      let output, errors, status =
        run_rpc_commands ~id:"stream-ok" ~directory ~config
          ~commands:["{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}"]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (occurrences output "\"type\":\"message_update\"" = 2);
      assert (contains output "\"text\":\"Hel\"");
      assert (contains output "\"text\":\"lo\"");
      assert (index_of output "\"type\":\"message_update\""
              < index_of output "\"type\":\"message_end\"");
      assert (contains output "\"text\":\"Hello\""))

let test_rpc_prompt_model_load_failure_resets_streaming () =
  (* Runner returns Error when the models file is unreadable; the prompt must
     still settle exactly once with aborted:true and clear prompt_active. *)
  with_temp_dir (fun directory ->
      let missing_config = Filename.concat directory "missing-models.json" in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"reset-load" ~cwd:"/tmp/work")
      in
      let output, errors, status =
        run_rpc_commands ~id:"reset-load" ~directory ~config:missing_config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}";
              "{\"id\":\"3\",\"type\":\"prompt\",\"message\":\"again\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (occurrences output "\"disposition\":\"started\"" = 2);
      assert (occurrences output "\"type\":\"agent_settled\"" = 2);
      assert (occurrences output "\"aborted\":true" = 2);
      assert (not (contains output "\"type\":\"message_end\""));
      assert (contains output "\"command\":\"get_state\",\"success\":true");
      assert (contains output "\"isStreaming\":false"))

let test_rpc_prompt_model_parse_failure_resets_streaming () =
  (* Fake curl returns non-JSON, so the model call fails and the run reports
     an error; the prompt must settle exactly once and clear prompt_active. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory "not-json" 0 in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"reset-parse" ~cwd:"/tmp/work")
      in
      let output, errors, status =
        run_rpc_commands ~id:"reset-parse" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (occurrences output "\"type\":\"agent_settled\"" = 1);
      assert (contains output "\"aborted\":true");
      assert (contains output "\"error\"");
      assert (not (contains output "\"type\":\"message_end\""));
      assert (contains output "\"isStreaming\":false"))

let test_rpc_command_errors_continue () =
  (* handle_command_safely must turn handler errors into success:false
     responses echoing the request id, and the server must keep serving. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory ok_reply 0 in
      let _ = ok (Store.create ~session_dir:directory ~id:"cmds" ~cwd:"/tmp/work") in
      let output, errors, status =
        run_rpc_commands ~id:"cmds" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"get_state\"}";
              "{\"id\":\"2\",\"type\":\"bogus\"}";
              "{\"id\":\"3\",\"type\":42}";
              "{\"id\":\"4\"}";
              "{\"type\":\"get_messages\"}";
              "{\"id\":\"5\",\"type\":\"prompt\"}";
              "{\"id\":\"6\",\"type\":\"prompt\",\"message\":42}";
              "42"; "\"hello\""; "[1,2]";
              "{\"id\":\"7\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      (* Three unknown types plus three non-object commands. *)
      assert (occurrences output "\"command\":\"unknown\",\"success\":false" = 6);
      assert
        (occurrences output
           "\"id\":\"2\",\"type\":\"response\",\"command\":\"unknown\",\"success\":false"
         = 1);
      assert (occurrences output "\"command\":\"prompt\",\"success\":false" = 2);
      assert (occurrences output "\"command\":\"get_state\",\"success\":true" = 2);
      assert (occurrences output "\"command\":\"get_messages\",\"success\":true" = 1);
      assert (not (contains output "agent_settled"));
      assert (not (contains output "\"disposition\":\"started\"")))

let test_rpc_missing_session_prompt_creates () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory ok_reply 0 in
      let session_dir = Filename.concat directory "missing/nested/sessions" in
      let output, errors, status =
        run_rpc_commands ~id:"missing" ~directory:session_dir ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}";
              "{\"id\":\"3\",\"type\":\"get_messages\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"prompt\",\"success\":true");
      assert (contains output "\"command\":\"get_state\",\"success\":true");
      assert (contains output "\"command\":\"get_messages\",\"success\":true");
      assert (contains output "\"disposition\":\"started\"");
      assert (contains output "\"aborted\":false");
      assert (contains output "agent_settled");
      assert (Sys.file_exists (Store.session_path session_dir "missing"));
      assert (Sys.is_directory (Store.workspace_path session_dir "missing")))

let test_rpc_corrupt_session_recovers () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"corrupt" ~cwd:"/tmp/work")
      in
      let session_file = Store.session_path directory "corrupt" in
      let output, errors, status =
        run_rpc_commands ~id:"corrupt" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"get_state\",\"success\":true");
      write session_file "not json\n";
      let output, errors, status =
        run_rpc_commands ~id:"corrupt" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"get_state\"}";
              "{\"id\":\"2\",\"type\":\"get_messages\"}";
              "{\"id\":\"3\",\"type\":\"prompt\",\"message\":\"hello\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"get_state\",\"success\":false");
      assert (contains output "\"command\":\"get_messages\",\"success\":false");
      assert (contains output "\"command\":\"prompt\",\"success\":false");
      assert (not (contains output "\"disposition\":\"started\""));
      assert (not (contains output "agent_settled"));
      write session_file
        ("{\"type\":\"session\",\"version\":3,\"id\":\"corrupt\","
         ^ "\"timestamp\":\"2026-12-21T00:00:00.000Z\",\"cwd\":\"/tmp/work\"}\n");
      let output, errors, status =
        run_rpc_commands ~id:"corrupt" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"get_state\",\"success\":true"))

let with_fake_server path f =
  Test_support.run_isolated (fun () ->
    Unix.putenv "BOILERPLATE_BIN" path;
    f ())

let with_env values f =
  Test_support.run_isolated (fun () ->
    List.iter
      (fun (name, value) ->
        match value with
        | Some value -> Unix.putenv name value
        | None -> failwith ("cannot unset " ^ name ^ " on this runtime"))
      values;
    f ())

let write_fake_server directory script =
  let path = Filename.concat directory "fake-server" in
  write path script;
  Unix.chmod path 0o755;
  path

let test_rpc_client_check_response () =
  (* check_response only fails on malformed JSON, a false response, or an
     aborted settlement; everything else is accepted as Ok. *)
  with_temp_dir (fun directory ->
      let models_path = Filename.concat directory "models.json" in
      let check script expected =
        let server = write_fake_server directory script in
        with_fake_server server (fun () ->
            expected
              (Rpc.client ~session_dir:directory ~id:"client-check"
                 ~provider_model:"local/model-name"
                 ~models_path ~prompt:"hello"))
      in
      let expect_ok value = function
        | Ok output -> assert (output = value)
        | Error error -> failwith ("expected Ok, got Error: " ^ error)
      in
      let expect_ok_contains fragment = function
        | Ok output -> assert (contains output fragment)
        | Error error -> failwith ("expected Ok, got Error: " ^ error)
      in
      let expect_error value = function
        | Error error -> assert (error = value)
        | Ok _ -> failwith "expected Error, got Ok"
      in
      let expect_any_error = function
        | Error _ -> ()
        | Ok _ -> failwith "expected Error, got Ok"
      in
      check "#!/bin/sh\ncat >/dev/null\nexit 0\n" (expect_ok "");
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s\\n' '{\"type\":\"message_start\"}'\nexit 0\n"
        (expect_ok_contains "message_start");
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s\\n' '{\"type\":\"response\",\"success\":42}'\nexit 0\n"
        (expect_ok_contains "success");
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s\\n' '{\"type\":\"agent_settled\"}'\nexit 0\n"
        (expect_ok_contains "agent_settled");
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s\\n' 'not json'\nexit 0\n" expect_any_error;
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s\\n' '{\"type\":\"response\",\"success\":false}'\nexit 0\n"
        (expect_error "RPC command failed");
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s\\n' '{\"type\":\"response\",\"success\":false,\"error\":\"boom\"}'\nexit 0\n"
        (expect_error "boom");
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":true}'\nexit 0\n"
        (expect_error "RPC command failed"))

let test_rpc_client_delivers_lines_before_server_exit () =
  with_temp_dir (fun directory ->
      let models_path = Filename.concat directory "models.json" in
      let release = Filename.concat directory "callback-released" in
      let script =
        "#!/bin/sh\ncat >/dev/null\n"
        ^ "printf '%s\\n' '{\"type\":\"message_start\"}'\n"
        ^ "count=0\n"
        ^ "while [ ! -f \"$RPC_CALLBACK_RELEASE\" ] && [ \"$count\" -lt 500 ]; do\n"
        ^ "  sleep 0.01\n"
        ^ "  count=$((count + 1))\n"
        ^ "done\n"
        ^ "if [ -f \"$RPC_CALLBACK_RELEASE\" ]; then\n"
        ^ "  printf '%s\\n' '{\"type\":\"message_end\"}'\n"
        ^ "fi\n"
        ^ "exit 0\n"
      in
      let server = write_fake_server directory script in
      with_env [ ("RPC_CALLBACK_RELEASE", Some release) ] (fun () ->
          with_fake_server server (fun () ->
              let lines = ref [] in
              match
                Rpc.client_with_callback ~session_dir:directory ~id:"client-lines"
                  ~provider_model:"local/model-name" ~models_path
                  ~prompt:"hello"
                  ~on_line:(fun line ->
                    lines := line :: !lines;
                    if contains line "message_start" then write release "")
              with
              | Error error -> failwith ("expected Ok, got Error: " ^ error)
              | Ok output ->
                let lines = List.rev !lines in
                assert (List.length lines = 2);
                assert (contains (List.hd lines) "message_start");
                assert (contains (List.hd (List.tl lines)) "message_end");
                assert (contains output "message_start");
                assert (contains output "message_end");
                assert (Sys.file_exists release))))

let test_rpc_client_nonzero_exit () =
  with_temp_dir (fun directory ->
      let models_path = Filename.concat directory "models.json" in
      let check script expected =
        let server = write_fake_server directory script in
        with_fake_server server (fun () ->
            match
              Rpc.client ~session_dir:directory ~id:"client-exit"
                ~provider_model:"local/model-name" ~models_path
                ~prompt:"hello"
            with
            | Error error -> assert (error = expected)
            | Ok _ -> failwith "expected Error, got Ok")
      in
      check "#!/bin/sh\ncat >/dev/null\nprintf '%s' 'stderr-only' >&2\nexit 7\n" "stderr-only\n";
      check
        "#!/bin/sh\ncat >/dev/null\nprintf '%s' 'stdout-text'\nprintf '%s' 'stderr-text' >&2\nexit 7\n"
        "stdout-text\nstderr-text\n")

let test_rpc_client_spawn_failure () =
  (* A missing BOILERPLATE_BIN executable must become Error, not a raise. *)
  with_temp_dir (fun directory ->
      with_fake_server "/definitely/no-such-executable" (fun () ->
          match
            Rpc.client ~session_dir:directory ~id:"client-spawn"
              ~provider_model:"local/model-name"
              ~models_path:(Filename.concat directory "models.json")
              ~prompt:"hello"
          with
          | Error _ -> ()
          | Ok _ -> failwith "expected Error, got Ok"))

let test_rpc_prompt_run_lock_failure_rejects_before_start () =
  (* A directory occupying the run-lock path makes lock acquisition fail;
     the prompt is rejected before activation and prompt_active stays clear. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory ok_reply 0 in
      let _ = ok (Store.create ~session_dir:directory ~id:"locked" ~cwd:"/tmp/work") in
      Unix.mkdir (Store.session_path directory "locked" ^ ".lock") 0o755;
      let output, errors, status =
        run_rpc_commands ~id:"locked" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"prompt\",\"success\":false");
      assert (contains output (Unix.error_message Unix.EISDIR));
      assert (not (contains output "\"disposition\":\"started\""));
      assert (not (contains output "\"type\":\"agent_settled\""));
      assert (not (contains output "\"type\":\"message_end\""));
      assert (contains output "\"isStreaming\":false"))

let test_rpc_prompt_run_lock_busy_rejected () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let marker = Filename.concat directory "lock-held" in
      let release = Filename.concat directory "lock-release" in
      let curl = Filename.concat directory "blocking-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' 'holding' > \"$LOCK_MARKER\"\nwhile [ ! -f \"$LOCK_RELEASE\" ]; do sleep 0.05; done\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"first reply\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "LOCK_MARKER" marker;
      Unix.putenv "LOCK_RELEASE" release;
      let _ = ok (Store.create ~session_dir:directory ~id:"busy" ~cwd:"/tmp/work") in
      let exe = main_exe () in
      let arguments =
        [| exe; "rpc"; "--session-dir"; directory; "--id"; "busy";
           "--provider-model"; "local/model-name"; "--models-path"; config |]
      in
      let first_out, first_in, first_err =
        Unix.open_process_args_full exe arguments (Unix.environment ())
      in
      let timer = ref None in
      let first_finished = ref false in
      Fun.protect
        ~finally:(fun () ->
          (match !timer with
          | Some pid ->
            (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
            (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())
          | None -> ());
          (try
             if not (Sys.file_exists release) then (
               let channel = open_out release in
               close_out channel)
           with Sys_error _ -> ());
          if not !first_finished then
            (try ignore (Unix.close_process_full (first_out, first_in, first_err))
             with Sys_error _ | Unix.Unix_error _ -> ());
          (try Sys.remove release with Sys_error _ -> ()))
        (fun () ->
          output_string first_in
            "{\"id\":\"first\",\"type\":\"prompt\",\"message\":\"hold\"}\n";
          flush first_in;
          wait_for_file marker;
          timer :=
            Some
              (Unix.create_process "/bin/sh"
                 [| "/bin/sh"; "-c";
                    "sleep 5; : > \"$LOCK_RELEASE\"" |]
                 Unix.stdin Unix.stdout Unix.stderr);
          let started = Unix.gettimeofday () in
          let output, errors, status =
            run_rpc_commands ~id:"busy" ~directory ~config
              ~commands:
                [ "{\"id\":\"2\",\"type\":\"prompt\",\"message\":\"second\"}";
                  "{\"id\":\"3\",\"type\":\"get_state\"}" ]
          in
          let elapsed = Unix.gettimeofday () -. started in
          assert (elapsed < 2.0);
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "\"command\":\"prompt\",\"success\":false");
          assert (contains output "already active in another process");
          assert (contains output "/new");
          assert (not (contains output "\"disposition\":\"started\""));
          assert (not (contains output "\"type\":\"agent_settled\""));
          assert (contains output "\"isStreaming\":false");
          let channel = open_out release in
          close_out channel;
          close_out first_in;
          let first_output = read_all first_out in
          let first_errors = read_all first_err in
          let first_status =
            Unix.close_process_full (first_out, first_in, first_err)
          in
          first_finished := true;
          assert_clean_exit first_status;
          assert (first_errors = "");
          assert (contains first_output "first reply");
          assert (contains first_output "\"aborted\":false")))

let test_rpc_default_session_id_from_cwd () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let sessions = Filename.concat directory "sessions" in
      let work = Filename.concat directory "work" in
      Unix.mkdir work 0o755;
      let expected = ok (Boilerplate.Session_id.of_directory work) in
      let previous = Sys.getcwd () in
      Unix.chdir work;
      Fun.protect
        ~finally:(fun () -> Unix.chdir previous)
        (fun () ->
          let exe = main_exe () in
          let arguments =
            [| exe; "rpc"; "--session-dir"; sessions;
               "--provider-model"; "local/model-name";
               "--models-path"; config |]
          in
          let out, input, err =
            Unix.open_process_args_full exe arguments (Unix.environment ())
          in
          output_string input
            "{\"id\":\"1\",\"type\":\"get_state\"}\n";
          close_out input;
          let output = read_all out in
          let errors = read_all err in
          let status = Unix.close_process_full (out, input, err) in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output ("\"sessionId\":\"" ^ expected ^ "\""));
          assert (Sys.file_exists (Store.session_path sessions expected))))

let test_rpc_invalid_session_id () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let output, errors, status =
        run_rpc_commands ~id:"../bad" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"get_state\"}";
              "{\"id\":\"2\",\"type\":\"get_messages\"}";
              "{\"id\":\"3\",\"type\":\"prompt\",\"message\":\"hello\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (occurrences output "\"success\":false" = 3);
      assert (contains output "invalid session id");
      assert (not (contains output "\"disposition\":\"started\""));
      assert (not (contains output "agent_settled")))

let json_field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let get_state_data output =
  let line =
    List.find
      (fun line -> contains line "\"command\":\"get_state\"")
      (String.split_on_char '\n' output)
  in
  match Yojson.Basic.from_string line with
  | `Assoc fields -> (
    match List.assoc_opt "data" fields with
    | Some data -> data
    | None -> failwith "get_state response has no data")
  | _ -> failwith "get_state response is not an object"

let get_cost_data output =
  let line =
    List.find
      (fun line -> contains line "\"command\":\"get_cost\"")
      (String.split_on_char '\n' output)
  in
  match Yojson.Basic.from_string line with
  | `Assoc fields -> (
    match List.assoc_opt "data" fields with
    | Some data -> data
    | None -> failwith "get_cost response has no data")
  | _ -> failwith "get_cost response is not an object"

let test_usage prompt completion total cached creation =
  { Model.prompt_tokens = prompt; completion_tokens = completion;
    total_tokens = total; cached_prompt_tokens = cached;
    cache_creation_tokens = creation; cost = None }

let write_raw_session ?subagent directory id entries =
  let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
  let header =
    Session.header_json ~id ~cwd:"/tmp/work"
      ~timestamp:"2026-12-22T00:00:00.000Z" ?subagent ()
  in
  let lines = Yojson.Basic.to_string header :: List.map Yojson.Basic.to_string entries in
  write (Store.session_path directory id) (String.concat "\n" lines ^ "\n")

let raw_message id parent_id role text =
  Session.message_json ~id ~parent_id ~timestamp:"2026-12-22T00:00:00.000Z"
    ~role ~text ~message_timestamp:0

let raw_usage id parent_id model_calls usage =
  Session.usage_json ~id ~parent_id ~timestamp:"2026-12-22T00:00:00.000Z"
    ~model_calls ~usage:(Model.usage_to_json usage)

let raw_usage_with_metadata id parent_id metadata model_calls usage =
  Session.usage_json_with_metadata ~metadata ~id ~parent_id
    ~timestamp:"2026-12-22T00:00:00.000Z" ~model_calls
    ~usage:(Model.usage_to_json usage)

let raw_tool_result id parent_id tool_name details =
  Session.tool_result_json ~id ~parent_id ~timestamp:"2026-12-22T00:00:00.000Z"
    ~tool_call_id:(id ^ "-call") ~tool_name ~text:"result" ~is_error:false
    ~message_timestamp:0 ~details:(Some details)

let test_rpc_get_state_metadata () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"meta" ~cwd:"/tmp/work") in
      let check provider_model expected =
        let output, errors, status =
          run_rpc_commands_with_provider ~provider_model ~id:"meta" ~directory ~config
            ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
        in
        assert_clean_exit status;
        assert (errors = "");
        assert (contains output "\"sessionId\":\"meta\"");
        assert
          (contains output
             ("\"sessionFile\":\"" ^ Store.session_path directory "meta" ^ "\""));
        assert (contains output expected)
      in
      check "local/model-name"
        "\"provider\":\"local\",\"modelId\":\"model-name\"";
      (* An empty provider or model component reports unknown instead. *)
      check "/" "\"provider\":\"unknown\",\"modelId\":\"unknown\"";
      check "provider/" "\"provider\":\"unknown\",\"modelId\":\"unknown\"";
      check "/model" "\"provider\":\"unknown\",\"modelId\":\"unknown\"")

let test_rpc_get_state_reports_version () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"versioned" ~cwd:"/tmp/work") in
      let output, errors, status =
        run_rpc_commands_with_provider ~provider_model:"local/model-name"
          ~id:"versioned" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let data = get_state_data output in
      assert (json_field "version" data = Some (`String Version.version));
      assert (json_field "activeSubagents" data = Some (`Int 0)))

let test_rpc_get_state_git_branch () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"git-branch" ~cwd:"/tmp/work")
      in
      let dot_git = Filename.concat directory ".git" in
      Unix.mkdir dot_git 0o755;
      let head = Filename.concat dot_git "HEAD" in
      let env =
        Array.append (Unix.environment ())
          [| "BOILERPLATE_PROJECT_DIR=" ^ directory |]
      in
      let request () =
        let output, errors, status =
          run_rpc_commands_with_provider_env ~env
            ~provider_model:"local/model-name" ~id:"git-branch" ~directory
            ~config ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
        in
        assert_clean_exit status;
        assert (errors = "");
        json_field "gitBranch" (get_state_data output)
      in
      write head "ref: refs/heads/main\n";
      assert (request () = Some (`String "main"));
      write head "0123456789abcdef0123456789abcdef01234567\n";
      assert (request () = Some `Null))

let test_rpc_session_name_command () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"named-rpc" ~cwd:"/tmp/work") in
      let output, errors, status =
        run_rpc_commands_with_provider ~provider_model:"local/model-name"
          ~id:"named-rpc" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"set_name\",\"name\":\"  My\\n  name  \"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"set_name\",\"success\":true");
      assert (contains output "\"sessionName\":\"My name\"");
      let data = get_state_data output in
      assert (json_field "sessionName" data = Some (`String "My name")))

let test_rpc_get_state_context_fields () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "context-models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\",\"contextWindow\":1000000}]}}}";
      let _ = ok (Store.create ~session_dir:directory ~id:"ctx" ~cwd:"/tmp/work") in
      ignore (ok (Store.append_message ~session_dir:directory ~id:"ctx"
                    ~role:"user" ~text:"hello"));
      let output, errors, status =
        run_rpc_commands_with_provider ~provider_model:"local/model-name"
          ~id:"ctx" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let data = get_state_data output in
      assert (json_field "contextWindow" data = Some (`Int 1_000_000));
      (match json_field "contextTokens" data with
       | Some (`Int tokens) -> assert (tokens > 0)
       | _ -> failwith "get_state has no contextTokens");
      assert (json_field "contextMessages" data = Some (`Int 1)))

let test_rpc_get_state_prompt_sources () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let replacement = Filename.concat directory "replacement.md" in
      let append = Filename.concat directory "append.md" in
      let context = Filename.concat directory "context" in
      let skills = Filename.concat directory "skills" in
      let demo = Filename.concat skills "demo" in
      let docs = Filename.concat directory "docs" in
      Unix.mkdir context 0o755;
      Unix.mkdir skills 0o755;
      Unix.mkdir demo 0o755;
      Unix.mkdir docs 0o755;
      write replacement "replacement instructions";
      write append "append instructions";
      write (Filename.concat context "early.md") "early context";
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      write (Filename.concat docs "index.md") "# Docs\n";
      let env =
        environment_with
          [ ("BOILERPLATE_SYSTEM_PROMPT_FILE", Some replacement);
            ("BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE", Some append);
            ("BOILERPLATE_CONTEXT_DIR", Some context);
            ("BOILERPLATE_SKILLS", Some skills);
            ("BOILERPLATE_DOCS_DIR", Some docs) ]
      in
      let output, errors, status =
        run_rpc_commands_with_env ~env ~id:"prompt-sources" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"get_state\"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let state_lines =
        String.split_on_char '\n' output
        |> List.filter (fun line -> contains line "\"command\":\"get_state\"")
      in
      assert (List.length state_lines = 2);
      let first = get_state_data (List.hd state_lines) in
      let second = get_state_data (List.nth state_lines 1) in
      assert (json_field "systemPromptSource" first =
              json_field "systemPromptSource" second);
      assert (json_field "systemPromptDetails" first =
              json_field "systemPromptDetails" second);
      let source =
        match json_field "systemPromptSource" first with
        | Some (`String source) -> source
        | _ -> failwith "get_state has no systemPromptSource string"
      in
      assert (contains source ("replacement=" ^ replacement));
      assert (contains source ("append=" ^ append));
      assert (contains source ("context=" ^ Filename.concat context "early.md"));
      assert (contains source ("skills=" ^ skills));
      assert (contains source ("docs=" ^ docs));
      assert (not (contains source "replacement instructions"));
      assert (not (contains source "early context"));
      let details =
        match json_field "systemPromptDetails" first with
        | Some details -> Yojson.Basic.to_string details
        | None -> failwith "get_state has no systemPromptDetails"
      in
      assert (contains details "\"kind\":\"replacement\"");
      assert (contains details "\"kind\":\"append\"");
      assert (contains details "\"kind\":\"context\"");
      assert (contains details "\"kind\":\"skills\"");
      assert (contains details "\"kind\":\"docs\""))

let test_rpc_get_state_empty_metrics () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"empty-metrics" ~cwd:"/tmp/work") in
      let output, errors, status =
        run_rpc_commands ~id:"empty-metrics" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let data = get_state_data output in
      assert (json_field "tokenStreaming" data = Some (`Bool true));
      assert (json_field "isStreaming" data = Some (`Bool false));
      assert (json_field "modelCalls" data = Some (`Int 0));
      assert (json_field "promptTokens" data = Some (`Int 0));
      assert (json_field "completionTokens" data = Some (`Int 0));
      assert (json_field "totalTokens" data = Some (`Int 0));
      assert (json_field "cachedPromptTokens" data = Some (`Int 0));
      assert (json_field "cacheCreationTokens" data = Some (`Int 0));
      assert (json_field "cacheHitRate" data = Some `Null);
      assert (json_field "cost" data = Some `Null);
      assert (json_field "costSubtotal" data = Some `Null);
      assert (json_field "contextMessages" data = Some (`Int 0));
      assert (json_field "sessionEntries" data = Some (`Int 0));
      assert (json_field "usageRecords" data = Some (`Int 0));
      assert (json_field "todoCount" data = Some (`Int 0));
      assert (json_field "todoItems" data = Some (`List []));
      assert (json_field "credentialsGranted" data = Some (`Bool false));
      assert
        (match json_field "sessionNetwork" data with
         | Some (`String mode) -> mode <> ""
         | _ -> false);
      assert (json_field "network" data <> None);
      assert (json_field "mounts" data <> None);
      assert (json_field "rerank" data <> None))

let test_rpc_get_state_todos () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let todo id parent todo_id text status sequence =
        Session.todo_json ~id ~parent_id:parent
          ~timestamp:"2026-12-22T00:00:00.000Z" ~todo_id ~text ~status ~sequence
      in
      write_raw_session directory "todos"
        [ todo "t1" None "todo-1" "Write tests" "pending" 1;
          todo "t2" (Some "t1") "todo-2" "Review changes" "in_progress" 2;
          todo "t3" (Some "t2") "todo-3" "Finished" "completed" 3;
          todo "t4" (Some "t3") "todo-4" "Hidden" "cancelled" 4;
          todo "t5" (Some "t4") "todo-5" "Malformed" "not-a-status" 5 ];
      let output, errors, status =
        run_rpc_commands ~id:"todos" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let data = get_state_data output in
      assert (json_field "todoCount" data = Some (`Int 2));
      match json_field "todoItems" data with
      | Some (`List items) ->
        assert (List.length items = 3);
        let first = List.nth items 0 in
        let second = List.nth items 1 in
        let third = List.nth items 2 in
        assert (json_field "todoId" first = Some (`String "todo-1"));
        assert (json_field "status" first = Some (`String "pending"));
        assert (json_field "text" first = Some (`String "Write tests"));
        assert (json_field "todoId" second = Some (`String "todo-2"));
        assert (json_field "status" second = Some (`String "in_progress"));
        assert (json_field "todoId" third = Some (`String "todo-3"));
        assert (json_field "status" third = Some (`String "completed"));
        assert (
          not
            (List.exists
               (fun item -> json_field "status" item = Some (`String "cancelled"))
               items))
      | _ -> failwith "get_state has no todoItems array")

let test_rpc_get_state_usage_metrics () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let first = test_usage (Some 10) (Some 4) None (Some 2) (Some 1) in
      let inactive = test_usage (Some 5) (Some 3) (Some 8) None (Some 2) in
      let last = test_usage (Some 2) (Some 1) (Some 3) (Some 1) None in
      write_raw_session directory "usage-metrics"
        [ raw_message "u1" None "user" "first";
          raw_usage "usage-1" (Some "u1") 2 first;
          raw_message "a1" (Some "u1") "assistant" "inactive";
          raw_message "u2" (Some "u1") "user" "second";
          raw_usage "usage-2" (Some "a1") 1 inactive;
          raw_usage "usage-3" (Some "u2") 4 last ];
      let output, errors, status =
        run_rpc_commands ~id:"usage-metrics" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let data = get_state_data output in
      assert (json_field "modelCalls" data = Some (`Int 7));
      assert (json_field "promptTokens" data = Some (`Int 17));
      assert (json_field "completionTokens" data = Some (`Int 8));
      assert (json_field "totalTokens" data = Some (`Int 11));
      assert (json_field "cachedPromptTokens" data = Some (`Int 3));
      assert (json_field "cacheCreationTokens" data = Some (`Int 3));
      assert (json_field "contextMessages" data = Some (`Int 2));
      assert (json_field "sessionEntries" data = Some (`Int 6));
      assert (json_field "usageRecords" data = Some (`Int 3));
      match json_field "cacheHitRate" data with
      | Some (`Float rate) -> assert (abs_float (rate -. (3.0 /. 17.0)) < 0.0001)
      | _ -> failwith "cacheHitRate was not a float")

let test_rpc_get_state_derives_total_tokens () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let first = test_usage (Some 10) (Some 4) None None None in
      let second = test_usage (Some 5) (Some 3) None None None in
      write_raw_session directory "derived-total"
        [ raw_message "u1" None "user" "hello";
          raw_usage "usage-1" (Some "u1") 1 first;
          raw_usage "usage-2" (Some "u1") 1 second ];
      let output, errors, status =
        run_rpc_commands ~id:"derived-total" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let data = get_state_data output in
      assert (json_field "promptTokens" data = Some (`Int 15));
      assert (json_field "completionTokens" data = Some (`Int 7));
      assert (json_field "totalTokens" data = Some (`Int 22));
      assert (json_field "cacheHitRate" data = Some `Null))

let test_rpc_get_state_cost_aggregation () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let cost1 : Model.cost =
        { input = 0.1; output = 0.2; cache_read = 0.03;
          cache_write = 0.04; total = 0.37 }
      in
      let cost2 : Model.cost =
        { input = 0.2; output = 0.3; cache_read = 0.04;
          cache_write = 0.09; total = 0.63 }
      in
      let priced cost =
        { (test_usage (Some 10) (Some 2) (Some 12) None None) with
          Model.cost = Some { calls = [Some cost] } }
      in
      let priced_pair =
        { (test_usage (Some 10) (Some 2) (Some 12) None None) with
          Model.cost = Some { calls = [Some cost1; Some cost2] } }
      in
      let request id =
        let output, errors, status =
          run_rpc_commands ~id ~directory ~config
            ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
        in
        assert_clean_exit status;
        assert (errors = "");
        get_state_data output
      in
      write_raw_session directory "priced-cost"
        [ raw_message "u1" None "user" "hello";
          raw_usage "cost-1" (Some "u1") 1 (priced cost1);
          raw_usage "cost-2" (Some "u1") 1 (priced cost2) ];
      let data = request "priced-cost" in
      (match json_field "cost" data, json_field "costSubtotal" data with
       | Some (`Float total), Some (`Float subtotal) ->
         assert (abs_float (total -. 1.0) < 0.0000001);
         assert (abs_float (subtotal -. 1.0) < 0.0000001)
       | _ -> failwith "fully priced session did not report a numeric cost");
      write_raw_session directory "mixed-cost"
        [ raw_message "u1" None "user" "hello";
          raw_usage "cost-1" (Some "u1") 1 (priced cost1);
          raw_usage "legacy" (Some "u1") 1
            (test_usage (Some 5) (Some 1) (Some 6) None None);
          raw_usage "cost-2" (Some "u1") 1 (priced cost2) ];
      let data = request "mixed-cost" in
      assert (json_field "cost" data = Some `Null);
      (match json_field "costSubtotal" data with
       | Some (`Float subtotal) -> assert (abs_float (subtotal -. 1.0) < 0.0000001)
       | _ -> failwith "mixed session lost its known subtotal");
      write_raw_session directory "mismatched-cost"
        [ raw_message "u1" None "user" "hello";
          raw_usage "mismatch" (Some "u1") 2 (priced cost1);
          raw_usage "cost-2" (Some "u1") 1 (priced cost2) ];
      let data = request "mismatched-cost" in
      assert (json_field "cost" data = Some `Null);
      (match json_field "costSubtotal" data with
       | Some (`Float subtotal) -> assert (abs_float (subtotal -. 0.63) < 0.0000001)
       | _ -> failwith "mismatched call count lost the other call's subtotal");
      write_raw_session directory "too-many-cost-calls"
        [ raw_message "u1" None "user" "hello";
          raw_usage "too-many" (Some "u1") 1 priced_pair ];
      let data = request "too-many-cost-calls" in
      assert (json_field "cost" data = Some `Null);
      assert (json_field "costSubtotal" data = Some `Null);
      write_raw_session directory "zero-cost-calls"
        [ raw_message "u1" None "user" "hello";
          raw_usage "zero" (Some "u1") 0 (priced cost1) ];
      let data = request "zero-cost-calls" in
      assert (json_field "cost" data = Some `Null);
      assert (json_field "costSubtotal" data = Some `Null);
      let text =
        Boilerplate.State_report.text
          (`Assoc ["cost", `Float 0.25; "costSubtotal", `Null])
      in
      assert (contains text "cost (USD): $0.250000");
      assert (contains text "cost subtotal (USD): unknown"))

let test_rpc_get_state_subagent_usage () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let priced total prompt completion cached creation =
        let cost : Model.cost =
          { input = total; output = 0.; cache_read = 0.; cache_write = 0.; total }
        in
        { (test_usage (Some prompt) (Some completion)
             (Some (prompt + completion)) (Some cached) (Some creation)) with
          Model.cost = Some { calls = [Some cost] } }
      in
      let id_ref id = `Assoc ["id", `String id] in
      let session_ref id = `Assoc ["sessionId", `String id] in
      let details refs = `Assoc ["children", `List refs] in
      let raw_subagent parent_id depth : Session.subagent = { parent_id; depth } in
      (* Duplicate references and a grandchild-to-root cycle must not duplicate
         usage or recurse forever. Run-style id and start-style sessionId
         references are both exercised. *)
      write_raw_session directory "root"
        [ raw_message "root-user" None "user" "root";
          raw_tool_result "root-child-result" (Some "root-user") "subagent"
            (details [id_ref "child"; id_ref "child"]);
          raw_message "root-assistant" (Some "root-child-result") "assistant" "done";
          raw_usage "root-usage" (Some "root-assistant") 1
            (priced 0.1 10 2 1 1) ];
      write_raw_session ~subagent:(raw_subagent "root" 1) directory "child"
        [ raw_message "child-user" None "user" "child";
          raw_tool_result "child-grand-result" (Some "child-user") "subagent"
            (details [session_ref "grandchild"]);
          raw_message "child-assistant" (Some "child-grand-result") "assistant"
            "done";
          raw_usage "child-usage" (Some "child-assistant") 1
            (priced 0.2 20 3 20 2) ];
      write_raw_session ~subagent:(raw_subagent "child" 2) directory "grandchild"
        [ raw_message "grand-user" None "user" "grand";
          raw_tool_result "grand-root-result" (Some "grand-user") "subagent"
            (details [session_ref "root"]);
          raw_message "grand-assistant" (Some "grand-root-result") "assistant"
            "done";
          raw_usage "grand-usage" (Some "grand-assistant") 1
            (priced 0.4 30 4 30 3) ];
      let request id =
        let output, errors, status =
          run_rpc_commands ~id ~directory ~config
            ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
        in
        assert_clean_exit status;
        assert (errors = "");
        get_state_data output
      in
      let assert_int_field name expected data =
        assert (json_field name data = Some (`Int expected))
      in
      let assert_float_field name expected data =
        match json_field name data with
        | Some (`Float value) ->
          assert (abs_float (value -. expected) < 0.0000001)
        | _ -> failwith ("missing numeric field " ^ name)
      in
      let data = request "root" in
      assert_int_field "modelCalls" 3 data;
      assert_int_field "promptTokens" 60 data;
      assert_int_field "completionTokens" 9 data;
      assert_int_field "totalTokens" 69 data;
      assert_int_field "cachedPromptTokens" 51 data;
      assert_int_field "cacheCreationTokens" 6 data;
      assert_int_field "usageRecords" 3 data;
      assert_int_field "modelCallsOwn" 1 data;
      assert_int_field "promptTokensOwn" 10 data;
      assert_int_field "completionTokensOwn" 2 data;
      assert_int_field "totalTokensOwn" 12 data;
      assert_int_field "modelCallsSubagents" 2 data;
      assert_int_field "promptTokensSubagents" 50 data;
      assert_int_field "completionTokensSubagents" 7 data;
      assert_int_field "totalTokensSubagents" 57 data;
      assert_int_field "cachedPromptTokensSubagents" 50 data;
      assert_int_field "usageRecordsOwn" 1 data;
      assert_int_field "usageRecordsSubagents" 2 data;
      assert (json_field "subagentUsageUnknown" data = Some (`Bool false));
      (match json_field "cacheHitRate" data with
       | Some (`Float rate) -> assert (abs_float (rate -. 0.1) < 0.0001)
       | _ -> failwith "cacheHitRate was not a float");
      assert_float_field "cost" 0.7 data;
      assert_float_field "costSubtotal" 0.7 data;
      assert_float_field "costOwn" 0.1 data;
      assert_float_field "costSubtotalOwn" 0.1 data;
      assert_float_field "costSubagents" 0.6 data;
      assert_float_field "costSubtotalSubagents" 0.6 data;
      let text = Boilerplate.State_report.text data in
      assert (contains text "own cost (USD): $0.100000");
      assert (contains text "subagent cost (USD): $0.600000");
      assert (contains text "subagent usage unknown: false");
      let parent = ok (Store.read ~session_dir:directory ~id:"root") in
      let child = ok (Store.read ~session_dir:directory ~id:"child") in
      let usage_count session =
        List.length
          (List.filter (fun entry -> entry.Session.kind = "usage")
             session.Session.entries)
      in
      assert (usage_count parent = 1);
      assert (usage_count child = 1);
      assert (List.length parent.Session.entries = 4);
      let before_append =
        ok (Usage_report.aggregate_session ~session_dir:directory ~id:"root")
      in
      assert (Usage_report.model_calls (Usage_report.own before_append) = 1);
      assert (Usage_report.model_calls (Usage_report.subagents before_append) = 2);
      assert (Usage_report.model_calls (Usage_report.inclusive before_append) = 3);
      let _ =
        ok
          (Store.append_usage ~session_dir:directory ~id:"child" ~model_calls:1
             ~usage:(priced 0.5 40 5 40 4))
      in
      let aggregate =
        ok
          (Usage_report.aggregate_session ~session_dir:directory ~id:"root")
      in
      assert (Usage_report.model_calls (Usage_report.own aggregate) = 1);
      assert (Usage_report.model_calls (Usage_report.subagents aggregate) = 3);
      assert (Usage_report.model_calls (Usage_report.inclusive aggregate) = 4))

let test_rpc_get_state_subagent_unknown_usage () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let priced =
        let cost : Model.cost =
          { input = 0.25; output = 0.; cache_read = 0.; cache_write = 0.;
            total = 0.25 }
        in
        { (test_usage (Some 10) (Some 2) (Some 12) None None) with
          Model.cost = Some { calls = [Some cost] } }
      in
      let child_ref id = `Assoc ["id", `String id; "sessionId", `String id] in
      let details ids = `Assoc ["children", `List (List.map child_ref ids)] in
      let raw_subagent parent_id depth : Session.subagent = { parent_id; depth } in
      let root_entries child =
        [ raw_message "root-user" None "user" "root";
          raw_tool_result "root-child-result" (Some "root-user") "subagent"
            (details [child]);
          raw_message "root-assistant" (Some "root-child-result") "assistant"
            "done";
          raw_usage "root-usage" (Some "root-assistant") 1 priced ]
      in
      write_raw_session directory "unknown-root" (root_entries "legacy-child");
      write_raw_session ~subagent:(raw_subagent "unknown-root" 1) directory
        "legacy-child"
        [ raw_message "legacy-user" None "user" "legacy";
          raw_usage "legacy-usage" (Some "legacy-user") 1
            (test_usage (Some 5) (Some 1) (Some 6) None None) ];
      write_raw_session directory "missing-root" (root_entries "missing-child");
      write_raw_session directory "malformed-root" (root_entries "malformed-child");
      write (Store.session_path directory "malformed-child") "{not jsonl}\n";
      write_raw_session directory "empty-child-root" (root_entries "empty-child");
      write_raw_session ~subagent:(raw_subagent "empty-child-root" 1) directory
        "empty-child" [ raw_message "empty-user" None "user" "empty" ];
      let request id =
        let output, errors, status =
          run_rpc_commands ~id ~directory ~config
            ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
        in
        assert_clean_exit status;
        assert (errors = "");
        get_state_data output
      in
      let data = request "unknown-root" in
      assert (json_field "cost" data = Some `Null);
      assert (json_field "costSubagents" data = Some `Null);
      assert (json_field "subagentUsageUnknown" data = Some (`Bool false));
      (match json_field "costSubtotal" data, json_field "costOwn" data with
       | Some (`Float subtotal), Some (`Float own) ->
         assert (abs_float (subtotal -. 0.25) < 0.0000001);
         assert (abs_float (own -. 0.25) < 0.0000001)
       | _ -> failwith "known own cost subtotal was lost");
      let data = request "missing-root" in
      assert (json_field "cost" data = Some `Null);
      (match json_field "costSubtotal" data with
       | Some (`Float subtotal) -> assert (abs_float (subtotal -. 0.25) < 0.0000001)
       | _ -> failwith "missing child discarded the known own subtotal");
      assert (json_field "modelCalls" data = Some (`Int 1));
      assert (json_field "promptTokens" data = Some (`Int 10));
      assert (json_field "modelCallsSubagents" data = Some (`Int 0));
      assert (json_field "promptTokensSubagents" data = Some (`Int 0));
      assert (json_field "usageRecordsSubagents" data = Some (`Int 0));
      assert (json_field "costSubagents" data = Some `Null);
      assert (json_field "subagentUsageUnknown" data = Some (`Bool true));
      let data = request "malformed-root" in
      assert (json_field "cost" data = Some `Null);
      assert (json_field "costSubagents" data = Some `Null);
      assert (json_field "subagentUsageUnknown" data = Some (`Bool true));
      (match json_field "costSubtotal" data with
       | Some (`Float subtotal) -> assert (abs_float (subtotal -. 0.25) < 0.0000001)
       | _ -> failwith "malformed child discarded the known own subtotal");
      (* A readable child with no usage adds no unknown call. Its component
         has no cost information, so the existing empty-cost rule stays null. *)
      let data = request "empty-child-root" in
      assert (json_field "subagentUsageUnknown" data = Some (`Bool false));
      assert (json_field "costSubagents" data = Some `Null);
      assert (json_field "costSubtotalSubagents" data = Some `Null);
      assert (json_field "modelCallsSubagents" data = Some (`Int 0));
      assert (json_field "usageRecordsSubagents" data = Some (`Int 0));
      (match json_field "cost" data, json_field "costSubtotal" data with
       | Some (`Float total), Some (`Float subtotal) ->
         assert (abs_float (total -. 0.25) < 0.0000001);
         assert (abs_float (subtotal -. 0.25) < 0.0000001)
       | _ -> failwith "readable empty child made the parent cost unknown"))

let test_rpc_get_cost_breakdown () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let priced total prompt completion cached creation =
        let cost : Model.cost =
          { input = total; output = 0.; cache_read = 0.; cache_write = 0.; total }
        in
        { (test_usage (Some prompt) (Some completion)
             (Some (prompt + completion)) (Some cached) (Some creation)) with
          Model.cost = Some { calls = [Some cost] } }
      in
      let metadata model_id =
        { Model_profile.provider = "local"; model_id; profile = None; thinking = "off" }
      in
      let id_ref id = `Assoc ["id", `String id] in
      let details refs = `Assoc ["children", `List refs] in
      let raw_subagent parent_id depth : Session.subagent = { parent_id; depth } in
      write_raw_session directory "root"
        [ raw_message "root-user" None "user" "root";
          raw_tool_result "root-child-result" (Some "root-user") "subagent"
            (details [id_ref "child"]);
          raw_message "root-assistant" (Some "root-child-result") "assistant" "done";
          raw_usage_with_metadata "root-usage" (Some "root-assistant")
            (metadata "a") 1 (priced 0.1 10 2 1 1) ];
      write_raw_session ~subagent:(raw_subagent "root" 1) directory "child"
        [ raw_message "child-user" None "user" "child";
          raw_usage_with_metadata "child-a" (Some "child-user") (metadata "a") 1
            (priced 0.2 20 3 20 2);
          raw_usage_with_metadata "child-b" (Some "child-user") (metadata "b") 1
            (priced 0.4 30 4 30 3) ];
      let output, errors, status =
        run_rpc_commands ~id:"root" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_cost\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      let data = get_cost_data output in
      let own =
        match json_field "own" data with Some value -> value | None -> failwith "missing own cost data"
      in
      let inclusive =
        match json_field "inclusive" data with
        | Some value -> value
        | None -> failwith "missing inclusive cost data"
      in
      let assert_int name expected json =
        assert (json_field name json = Some (`Int expected))
      in
      let assert_float name expected json =
        match json_field name json with
        | Some (`Float value) -> assert (abs_float (value -. expected) < 0.0000001)
        | _ -> failwith ("missing numeric field " ^ name)
      in
      assert_int "modelCalls" 1 own;
      assert_int "modelCalls" 3 inclusive;
      assert_float "cost" 0.1 own;
      assert_float "cost" 0.7 inclusive;
      assert_float "costSubtotal" 0.7 inclusive;
      assert_float "cacheHitRate" 0.1 own;
      assert_float "cacheHitRate" 0.85 inclusive;
      let models =
        match json_field "models" data with
        | Some (`List models) -> models
        | _ -> failwith "missing per-model cost data"
      in
      assert (List.length models = 2);
      let model model_id =
        List.find
          (fun candidate ->
            match json_field "model" candidate with
            | Some (`Assoc fields) -> List.assoc_opt "modelId" fields = Some (`String model_id)
            | _ -> false)
          models
      in
      let model_a = model "a" in
      let model_b = model "b" in
      assert_int "modelCalls" 2 model_a;
      assert_int "totalTokens" 35 model_a;
      assert_float "cost" 0.3 model_a;
      assert_float "cacheHitRate" 0.7 model_a;
      assert_int "modelCalls" 1 model_b;
      assert_int "totalTokens" 34 model_b;
      assert_float "cost" 0.4 model_b;
      assert_float "cacheHitRate" 1.0 model_b;
      let text = Boilerplate.State_report.cost_text data in
      assert (contains text "own:");
      assert (contains text "inclusive:");
      assert (contains text "local/a");
      assert (contains text "cost (USD): $0.300000")
  )

let test_rpc_prompt_multiple_tool_failures_allow_recovery () =
  (* Two unknown tools in one turn both produce failed results; the model can
     recover on the next turn. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\ncount=0\n"
         ^ "if [ -f \"$CURL_CALL_COUNT\" ]; then count=$(cat \"$CURL_CALL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_CALL_COUNT\"\n"
         ^ "while [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
         ^ "if [ \"$count\" -eq 1 ]; then\n"
         ^ "  printf '%s' '"
         ^ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
         ^ "\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"first_bad\",\"arguments\":{}}},"
         ^ "{\"id\":\"call-2\",\"function\":{\"name\":\"second_bad\",\"arguments\":{}}}]}}]}' > \"$out\"\n"
         ^ "else\n  printf '%s' '" ^ ok_reply ^ "' > \"$out\"\nfi\n");
      Unix.chmod curl 0o755;
      with_env [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter) ] (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"multi-bad" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"multi-bad" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"tool_result\"" = 2);
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":false");
          assert (contains output "\"type\":\"message_end\"");
          assert (not (contains output "\"error\":\"unsupported tool: first_bad\""));
          assert (not (contains output "\"error\":\"unsupported tool: second_bad\""));
          let channel = open_in_bin counter in
          let calls =
            Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
                int_of_string (String.trim (really_input_string channel (in_channel_length channel))))
          in
          assert (calls = 2)))

let test_rpc_prompt_tool_failure_then_recovery () =
  (* A tool that exits nonzero records an error result but the model may
     still recover on the next turn. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\ncount=0\n"
         ^ "if [ -f \"$CURL_CALL_COUNT\" ]; then count=$(cat \"$CURL_CALL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_CALL_COUNT\"\n"
         ^ "while [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
         ^ "if [ \"$count\" -eq 1 ]; then\n"
         ^ "  printf '%s' '"
         ^ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
         ^ "\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"shell\",\"arguments\":{\"command\":\"exit 7\"}}}]}}]}' > \"$out\"\n"
         ^ "else\n  printf '%s' '" ^ ok_reply ^ "' > \"$out\"\nfi\n");
      Unix.chmod curl 0o755;
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      with_env
        [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
          ("BOILERPLATE_SANDBOX", Some fake_sandbox) ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"recover" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"recover" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}";
                  "{\"id\":\"2\",\"type\":\"get_messages\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"tool_result\"" = 1);
          assert (contains output "\"aborted\":false");
          assert (contains output "\"type\":\"message_end\"");
          assert (contains output "\"[exit 7]\"");
          let channel = open_in_bin counter in
          let calls =
            Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
                int_of_string (String.trim (really_input_string channel (in_channel_length channel))))
          in
          assert (calls = 2)))

let test_rpc_get_messages_details_serialization () =
  (* A tool result with details:null keeps the field; one without details
     omits it. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"details" ~cwd:"/tmp/work")
      in
      let stamp = "\"timestamp\":\"2026-12-21T00:00:00.000Z\"" in
      write (Store.session_path directory "details")
        ("{\"type\":\"session\",\"version\":3,\"id\":\"details\"," ^ stamp
         ^ ",\"cwd\":\"/tmp/work\"}\n"
         ^ "{\"type\":\"message\",\"id\":\"m1\",\"parentId\":null," ^ stamp
         ^ ",\"message\":{\"role\":\"user\",\"content\":\"hello\"," ^ stamp ^ "}}\n"
         ^ "{\"type\":\"message\",\"id\":\"m2\",\"parentId\":\"m1\"," ^ stamp
         ^ ",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"hi\"}]," ^ stamp ^ "}}\n"
         ^ "{\"type\":\"message\",\"id\":\"m3\",\"parentId\":\"m2\"," ^ stamp
         ^ ",\"message\":{\"role\":\"toolResult\",\"toolCallId\":\"c1\",\"toolName\":\"shell\",\"content\":[{\"type\":\"text\",\"text\":\"out\"}],\"isError\":false,\"details\":null," ^ stamp ^ "}}\n"
         ^ "{\"type\":\"message\",\"id\":\"m4\",\"parentId\":\"m3\"," ^ stamp
         ^ ",\"message\":{\"role\":\"toolResult\",\"toolCallId\":\"c2\",\"toolName\":\"shell\",\"content\":[{\"type\":\"text\",\"text\":\"out\"}],\"isError\":false," ^ stamp ^ "}}\n");
      let output, errors, status =
        run_rpc_commands ~id:"details" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_messages\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"get_messages\",\"success\":true");
      assert (contains output "\"role\":\"user\",\"content\":\"hello\"");
      assert (contains output "\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"hi\"}]");
      assert (contains output "\"toolCallId\":\"c1\"");
      assert (contains output "\"toolName\":\"shell\"");
      assert (occurrences output "\"details\":" = 1);
      assert (contains output "\"details\":null"))

let test_rpc_get_messages_derives_legacy_tool_summary () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        ok
          (Store.create ~session_dir:directory ~id:"legacy-summary"
             ~cwd:"/tmp/work")
      in
      let stamp = "\"timestamp\":\"2026-12-21T00:00:00.000Z\"" in
      write (Store.session_path directory "legacy-summary")
        ("{\"type\":\"session\",\"version\":3,\"id\":\"legacy-summary\","
         ^ stamp ^ ",\"cwd\":\"/tmp/work\"}\n"
         ^ "{\"type\":\"message\",\"id\":\"m1\",\"parentId\":null,"
         ^ stamp
         ^ ",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"toolCall\",\"id\":\"c1\",\"name\":\"shell\",\"arguments\":{\"command\":\"printf hello\"}}],"
         ^ stamp ^ "}}\n"
         ^ "{\"type\":\"message\",\"id\":\"m2\",\"parentId\":\"m1\","
         ^ stamp
         ^ ",\"message\":{\"role\":\"toolResult\",\"toolCallId\":\"c1\",\"toolName\":\"shell\",\"content\":[{\"type\":\"text\",\"text\":\"raw output\"}],\"isError\":false,"
         ^ stamp ^ "}}\n");
      let output, errors, status =
        run_rpc_commands ~id:"legacy-summary" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_messages\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"replaySummary\":\"shell \\\"printf hello\\\"\""))

let test_rpc_get_messages_derives_summary_for_null_and_other_details () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        ok
          (Store.create ~session_dir:directory ~id:"legacy-details"
             ~cwd:"/tmp/work")
      in
      let stamp = "\"timestamp\":\"2026-12-21T00:00:00.000Z\"" in
      write (Store.session_path directory "legacy-details")
        ("{\"type\":\"session\",\"version\":3,\"id\":\"legacy-details\","
         ^ stamp ^ ",\"cwd\":\"/tmp/work\"}\n"
         ^ "{\"type\":\"message\",\"id\":\"m1\",\"parentId\":null,"
         ^ stamp
         ^ ",\"message\":{\"role\":\"assistant\",\"content\":["
         ^ "{\"type\":\"toolCall\",\"id\":\"c1\",\"name\":\"shell\",\"arguments\":{\"command\":\"printf one\"}},"
         ^ "{\"type\":\"toolCall\",\"id\":\"c2\",\"name\":\"shell\",\"arguments\":{\"command\":\"printf two\"}}]"
         ^ "," ^ stamp ^ "}}\n"
         ^ "{\"type\":\"message\",\"id\":\"m2\",\"parentId\":\"m1\","
         ^ stamp
         ^ ",\"message\":{\"role\":\"toolResult\",\"toolCallId\":\"c1\",\"toolName\":\"shell\",\"content\":[{\"type\":\"text\",\"text\":\"raw one\"}],\"isError\":false,\"details\":null,"
         ^ stamp ^ "}}\n"
         ^ "{\"type\":\"message\",\"id\":\"m3\",\"parentId\":\"m2\","
         ^ stamp
         ^ ",\"message\":{\"role\":\"toolResult\",\"toolCallId\":\"c2\",\"toolName\":\"shell\",\"content\":[{\"type\":\"text\",\"text\":\"raw two\"}],\"isError\":false,\"details\":{\"other\":1},"
         ^ stamp ^ "}}\n");
      let output, errors, status =
        run_rpc_commands ~id:"legacy-details" ~directory ~config
          ~commands:[ "{\"id\":\"1\",\"type\":\"get_messages\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"replaySummary\":\"shell \\\"printf one\\\"\"");
      assert (contains output "\"replaySummary\":\"shell \\\"printf two\\\"\""))

let test_rpc_prompt_steering_and_follow_up_clean_hidden_unicode () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "hidden-rpc-input" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let request_log = Filename.concat directory "hidden-requests.jsonl" in
      let curl_started = Filename.concat directory "hidden-curl-started" in
      let curl_release = Filename.concat directory "hidden-curl-release" in
      let curl = Filename.concat directory "hidden-curl" in
      write curl
        ("#!/bin/sh\n"
         ^ "out=\nrequest=\n"
         ^ "while [ $# -gt 0 ]; do\n"
         ^ "  case \"$1\" in\n"
         ^ "    --output) out=$2; shift 2 ;;\n"
         ^ "    --data-binary) request=$2; shift 2 ;;\n"
         ^ "    *) shift ;;\n"
         ^ "  esac\ndone\n"
         ^ "request=${request#@}\n"
         ^ "cat \"$request\" >> \"$CURL_REQUEST_LOG\"\n"
         ^ "printf '\\n' >> \"$CURL_REQUEST_LOG\"\n"
         ^ "printf '%s' started > \"$CURL_STARTED\"\n"
         ^ "while [ ! -f \"$CURL_RELEASE\" ]; do sleep 0.02; done\n"
         ^ "printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok reply\"}}]}' > \"$out\"\n");
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_REQUEST_LOG" request_log;
      Unix.putenv "CURL_STARTED" curl_started;
      Unix.putenv "CURL_RELEASE" curl_release;
      let exe = main_exe () in
      let arguments =
        [| exe; "rpc"; "--session-dir"; directory; "--id"; id;
           "--provider-model"; "local/model-name"; "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments (Unix.environment ())
      in
      let send command =
        output_string server_in command;
        output_char server_in '\n';
        flush server_in
      in
      let read_record () =
        read_line_deadline (Unix.descr_of_in_channel server_out)
          (Unix.gettimeofday () +. 10.)
      in
      let payload = "\xF3\xA0\x81\x8F" in
      let json_string text = Yojson.Basic.to_string (`String text) in
      send
        ("{\"id\":\"1\",\"type\":\"prompt\",\"message\":"
         ^ json_string ("prompt" ^ payload) ^ "}");
      let started_response = read_record () in
      let message_start = read_record () in
      wait_for_file curl_started;
      send
        ("{\"id\":\"2\",\"type\":\"steer\",\"message\":"
         ^ json_string ("steer" ^ payload) ^ "}");
      let steer_response = read_record () in
      send
        ("{\"id\":\"3\",\"type\":\"follow_up\",\"message\":"
         ^ json_string ("follow" ^ payload) ^ "}");
      let follow_up_response = read_record () in
      write curl_release "";
      let captured = Buffer.create 4096 in
      List.iter
        (fun line ->
          Buffer.add_string captured line;
          Buffer.add_char captured '\n')
        [ started_response; message_start; steer_response; follow_up_response ];
      let rec read_until_settled () =
        let line = read_record () in
        Buffer.add_string captured line;
        Buffer.add_char captured '\n';
        if not (contains line "\"type\":\"agent_settled\"") then
          read_until_settled ()
      in
      read_until_settled ();
      close_out server_in;
      Buffer.add_string captured (read_all server_out);
      let errors = read_all server_err in
      let status = Unix.close_process_full (server_out, server_in, server_err) in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains started_response "\"disposition\":\"started\"");
      assert (contains started_response "\"hiddenUnicode\"");
      assert (contains steer_response "\"disposition\":\"queued\"");
      assert (contains steer_response "\"hiddenUnicode\"");
      assert (contains follow_up_response "\"disposition\":\"queued\"");
      assert (contains follow_up_response "\"hiddenUnicode\"");
      let output = Buffer.contents captured in
      assert (not (contains output payload));
      let requests = read_file request_log in
      assert (contains requests "prompt");
      assert (contains requests "steer");
      assert (contains requests "follow");
      assert (not (contains requests payload));
      let session = read_file (Store.session_path directory id) in
      assert (not (contains session payload)))

let test_rpc_prompt_empty_message_and_id_handling () =
  (* An empty message is a valid prompt; response id handling echoes string
     ids (including empty), and omits numeric or missing ids. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory ok_reply 0 in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"ids" ~cwd:"/tmp/work")
      in
      let output, errors, status =
        run_rpc_commands ~id:"ids" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"\"}";
              "{\"id\":\"\",\"type\":\"get_state\"}";
              "{\"id\":42,\"type\":\"get_state\"}";
              "{\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (occurrences output "\"disposition\":\"started\"" = 1);
      assert (occurrences output "\"type\":\"message_start\"" = 1);
      assert (occurrences output "\"type\":\"message_end\"" = 1);
      assert (occurrences output "\"type\":\"agent_settled\"" = 1);
      assert
        (index_of output "\"disposition\":\"started\""
         < index_of output "\"type\":\"message_start\""
         && index_of output "\"type\":\"message_start\""
            < index_of output "\"type\":\"message_end\""
         && index_of output "\"type\":\"message_end\""
            < index_of output "\"type\":\"agent_settled\""
         && index_of output "\"type\":\"agent_settled\""
            < index_of output "\"id\":\"\",\"type\":\"response\"");
      assert (contains output "\"content\":\"\"");
      assert (contains output "\"aborted\":false");
      assert (occurrences output "\"id\":\"\"" = 1);
      assert (occurrences output "\"id\":\"1\",\"type\":\"response\"" = 1);
      (* Only the prompt and empty-id responses carry an id. *)
      assert (occurrences output "\"id\":" = 2);
      assert (occurrences output "\"command\":\"get_state\",\"success\":true" = 3))

let test_rpc_client_rejects_missing_option_values () =
  with_temp_dir (fun directory ->
      List.iter
        (fun option ->
          let arguments =
            [| main_exe (); "--session-dir"; directory; "rpc-client"; option |]
          in
          let server_out, server_in, server_err =
            Unix.open_process_args_full (main_exe ()) arguments
              (Unix.environment ())
          in
          close_out server_in;
          let output = read_all server_out in
          let errors = read_all server_err in
          let status = Unix.close_process_full (server_out, server_in, server_err) in
          assert (status = Unix.WEXITED 2);
          assert (output = "");
          assert (contains errors "needs an argument"))
        [ "--id"; "--provider-model"; "--models-path" ])

let test_rpc_client_without_boilerplate_bin () =
  (* With BOILERPLATE_BIN unset, Rpc.client spawns Sys.executable_name;
     through main.exe rpc-client that is main.exe itself. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory ok_reply 0 in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"client-fallback" ~cwd:"/tmp/work")
      in
      let env =
        List.filter
          (fun entry -> not (String.starts_with ~prefix:"BOILERPLATE_BIN=" entry))
          (Array.to_list (Unix.environment ()))
        |> Array.of_list
      in
      let arguments =
        [| main_exe (); "--session-dir"; directory; "rpc-client"; "--id";
           "client-fallback";
           "--provider-model"; "local/model-name";
           "--models-path"; config; "hello" |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full (main_exe ()) arguments env
      in
      close_out server_in;
      let output = read_all server_out in
      let errors = read_all server_err in
      let status = Unix.close_process_full (server_out, server_in, server_err) in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "ok reply");
      assert (contains output "\"aborted\":false");
      assert (occurrences output "\"type\":\"response\"" = 1);
      assert (occurrences output "\"type\":\"agent_settled\"" = 1))

let test_rpc_prompt_tool_result_append_failure () =
  (* A shell tool that corrupts the session file makes the tool-result
     append fail: the tool_result event still fires with the append error
     in its details, the prompt settles aborted, and no second model turn
     runs. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\ncount=0\n"
         ^ "if [ -f \"$CURL_CALL_COUNT\" ]; then count=$(cat \"$CURL_CALL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_CALL_COUNT\"\n"
         ^ "while [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
         ^ "printf '%s' '"
         ^ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
         ^ "\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"shell\","
         ^ "\"arguments\":{\"command\":\"printf \\\"not json\\\\n\\\" > ../corrupt-tool.jsonl\"}}}]}}]}' > \"$out\"\n");
      Unix.chmod curl 0o755;
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      with_env
        [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
          ("BOILERPLATE_SANDBOX", Some fake_sandbox) ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"corrupt-tool" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"corrupt-tool" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"tool_result\"" = 1);
          assert (contains output "\"details\":{\"error\":\"JSONL line 1");
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":true");
          assert (contains output "JSONL line 1");
          assert
            (index_of output "\"type\":\"tool_result\""
             < index_of output "\"type\":\"agent_settled\"");
          assert (not (contains output "\"type\":\"message_end\""));
          let channel = open_in_bin counter in
          let calls =
            Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
                int_of_string (String.trim (really_input_string channel (in_channel_length channel))))
          in
          assert (calls = 1)))

let test_rpc_prompt_first_turn_append_failure () =
  (* The model call corrupts the session file, so the first-turn append
     fails: the prompt settles aborted with the parse error. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = write_sequence_curl directory [ ok_reply ] in
      with_env
        [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
          ("CURL_CORRUPT_ON", Some "1");
          ("CURL_CORRUPT_PATH", Some (Store.session_path directory "first-append")) ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"first-append" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"first-append" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
                  "{\"id\":\"2\",\"type\":\"get_state\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":true");
          assert (contains output "JSONL line 1");
          assert (not (contains output "\"type\":\"message_end\""));
          (* The session file is corrupt, so get_state fails too. *)
          assert (contains output "\"command\":\"get_state\",\"success\":false")))

let test_rpc_prompt_later_append_failure () =
  (* After one successful tool turn, the second model call corrupts the
     session file. A no-tool reply then fails its append, and a tool call
     fails its tool-call append; both settle aborted. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      let check ~id ~responses ~expected_tool_results =
        let curl = write_sequence_curl directory responses in
        with_env
          [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
            ("BOILERPLATE_SANDBOX", Some fake_sandbox);
            ("CURL_CORRUPT_ON", Some "2");
            ("CURL_CORRUPT_PATH", Some (Store.session_path directory id)) ]
          (fun () ->
            if Sys.file_exists counter then Sys.remove counter;
            let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
            let output, errors, status =
              run_rpc_commands ~id ~directory ~config
                ~commands:[ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}" ]
            in
            assert_clean_exit status;
            assert (errors = "");
            assert (occurrences output "\"type\":\"tool_result\"" = expected_tool_results);
            assert (occurrences output "\"type\":\"agent_settled\"" = 1);
            assert (contains output "\"aborted\":true");
            assert (contains output "JSONL line 1");
            assert (not (contains output "\"type\":\"message_end\""));
            let channel = open_in_bin counter in
            let calls =
              Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
                  int_of_string
                    (String.trim (really_input_string channel (in_channel_length channel))))
            in
            assert (calls = 2))
      in
      check ~id:"later-reply" ~responses:[ shell_true_response "call-1"; ok_reply ]
        ~expected_tool_results:1;
      check ~id:"later-tool"
        ~responses:[ shell_true_response "call-1"; shell_true_response "call-2" ]
        ~expected_tool_results:1)

let test_run_tools_loop_exhaustion_exits_one () =
  (* The run_tools wrapper converts a run with error=Some into Error; the
     CLI must exit 1 with the loop error on stderr and nothing on stdout. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let curl = write_sequence_curl directory [ shell_true_response "call-1" ] in
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      with_env
        [ ("CURL", Some curl);
          ("BOILERPLATE_SANDBOX", Some fake_sandbox);
          ("BOILERPLATE_MODELS", Some config) ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"cli-loop" ~cwd:"/tmp/work")
          in
          let arguments =
            [| main_exe (); "--session-dir"; directory; "run-tools"; "cli-loop";
               "local/model-name"; "go" |]
          in
          let server_out, server_in, server_err =
            Unix.open_process_args_full (main_exe ()) arguments
              (environment_with [ ("BOILERPLATE_MAX_TURNS", Some "20") ])
          in
          close_out server_in;
          let output = read_all server_out in
          let errors = read_all server_err in
          let status = Unix.close_process_full (server_out, server_in, server_err) in
          assert (match status with Unix.WEXITED 1 -> true | _ -> false);
          assert (output = "");
          assert (contains errors "tool loop exceeded 20 model turns")))

let test_run_tools_detailed_result_ordering () =
  (* Detailed runs report tool results in execution order and a plain Ok
     run for a successful final reply. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl =
        write_sequence_curl directory
          [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
            ^ "\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"shell\",\"arguments\":{\"command\":\"true\"}}},"
            ^ "{\"id\":\"call-2\",\"function\":{\"name\":\"shell\",\"arguments\":{\"command\":\"true\"}}}]}}]}";
            ok_reply ]
      in
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      with_env
        [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
          ("BOILERPLATE_SANDBOX", Some fake_sandbox) ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"detailed" ~cwd:"/tmp/work")
          in
          match
            Runner.run_tools_detailed ~session_dir:directory ~id:"detailed"
              ~provider_model:"local/model-name" ~models_path:config
              ~prompt:"go"
          with
          | Ok run ->
            assert (run.Runner.reply = Some "ok reply");
            assert (run.Runner.error = None);
            assert (List.map (fun (id, _, _) -> id) run.Runner.tool_results
                    = [ "call-1"; "call-2" ])
          | Error error -> failwith ("run_tools_detailed failed: " ^ error)))

let test_run_tools_detailed_unknown_tool_allows_recovery () =
  (* An unknown tool produces a failed result and the next model turn can
     recover with a final reply. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl =
        write_sequence_curl directory
          [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
            ^ "\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"nope\",\"arguments\":{}}}]}}]}";
            ok_reply ]
      in
      with_env
        [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter) ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"detailed-bad" ~cwd:"/tmp/work")
          in
          match
            Runner.run_tools_detailed ~session_dir:directory ~id:"detailed-bad"
              ~provider_model:"local/model-name" ~models_path:config
              ~prompt:"go"
          with
          | Ok run ->
            assert (run.Runner.reply = Some "ok reply");
            assert (run.Runner.error = None);
            assert (run.Runner.model_calls = 2)
          | Error error -> failwith ("expected a recovered detailed run, got Error: " ^ error)))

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

let injected_model_capability ~responses ~completions ~received_schemas :
    Model.capability =
  let complete_detailed ~on_text_delta ~messages:_ ~tools =
    completions := !completions + 1;
    received_schemas := tools :: !received_schemas;
    match !responses with
    | [] -> failwith "unexpected second model turn"
    | response :: rest ->
      responses := rest;
      if response.Model.text <> "" then on_text_delta response.Model.text;
      Ok response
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

let injected_tool_schema = `Assoc ["name", `String "injected"]

let injected_tools_capability ~execute_detailed : Tools.capability =
  { Tools.schemas = [injected_tool_schema];
    execute = (fun ~session_dir:_ ~id:_ ~call:_ -> Error "unexpected execute");
    execute_detailed;
    output_text = (fun output -> "injected:" ^ Tools.output_text output) }

let test_run_tools_injected_capabilities () =
  with_temp_dir (fun directory ->
      let id = "injected-success" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let tool_call =
        { Model.argument_error = None; Model.id = "call-1"; name = "injected"; arguments = `Assoc [] }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [tool_call];
              usage = Model.empty_usage; finish_reason = None };
            { Model.text = "final reply"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let model_capability =
        injected_model_capability ~responses ~completions ~received_schemas
      in
      let forwarded = ref [] in
      let details = `Assoc ["responseId", `String "injected-details"] in
      let tools =
        injected_tools_capability
          ~execute_detailed:(fun ~store:_ ~provider_model ~models_path ~session_dir ~id ~call ->
            forwarded :=
              (provider_model, models_path, session_dir, id, call) :: !forwarded;
            Ok
              ({ Tool.stdout = "tool output"; stderr = ""; exit_code = 0;
                 truncated = false },
               Some details))
      in
      let callbacks = ref [] in
      let deltas = ref [] in
      let run =
        ok
          (Runner.run_tools_with_capabilities_and_callback ~model_capability ~tools
             ~on_text_delta:(fun text -> deltas := text :: !deltas)
             ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
             ~session_dir:directory ~id ~provider_model:"injected/provider"
             ~models_path:"injected-models.json" ~prompt:"go")
      in
      assert (!completions = 2);
      assert
        (List.rev !received_schemas = [[injected_tool_schema]; [injected_tool_schema]]);
      assert
        (List.rev !forwarded =
         [("injected/provider", "injected-models.json", directory, id, tool_call)]);
      assert (List.rev !callbacks = [("call-1", "injected", Some details, None)]);
      assert (List.rev !deltas = ["final reply"]);
      assert (run.Runner.reply = Some "final reply");
      assert (run.Runner.error = None);
      assert (run.Runner.tool_results = [("call-1", "injected", Some details)]);
      let session = ok (Store.read ~session_dir:directory ~id) in
      let messages = ok (Context.messages session) in
      assert
        (List.map (fun message -> message.Context.role) messages
         = ["user"; "assistant"; "toolResult"; "assistant"]);
      let tool_message =
        List.find (fun message -> message.Context.role = "toolResult") messages
      in
      assert (tool_message.Context.tool_call_id = Some "call-1");
      assert (tool_message.Context.tool_name = Some "injected");
      assert (tool_message.Context.details = Some details);
      assert
        (contains (Yojson.Basic.to_string tool_message.Context.content)
           "injected:tool output"))

let test_run_tools_injected_tool_error_allows_retry () =
  with_temp_dir (fun directory ->
      let id = "injected-error" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let tool_call =
        { Model.argument_error = None; Model.id = "call-1"; name = "injected"; arguments = `Assoc [] }
      in
      let responses =
        ref
          [ { Model.text = ""; thinking = None; tool_calls = [tool_call];
              usage = Model.empty_usage; finish_reason = None };
            { Model.text = "recovered"; thinking = None; tool_calls = [];
              usage = Model.empty_usage; finish_reason = None } ]
      in
      let completions = ref 0 in
      let received_schemas = ref [] in
      let model_capability =
        injected_model_capability ~responses ~completions ~received_schemas
      in
      let executions = ref 0 in
      let tools =
        injected_tools_capability
          ~execute_detailed:(fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
            executions := !executions + 1;
            Error "injected tool failure")
      in
      let callbacks = ref [] in
      let run =
        ok
          (Runner.run_tools_with_capabilities_and_callback ~model_capability ~tools
             ~on_text_delta:(fun _ -> ())
             ~on_tool_result:(fun result -> callbacks := result :: !callbacks)
             ~session_dir:directory ~id ~provider_model:"injected/provider"
             ~models_path:"injected-models.json" ~prompt:"go")
      in
      assert (!completions = 2);
      assert (!executions = 1);
      assert
        (List.rev !received_schemas = [[injected_tool_schema]; [injected_tool_schema]]);
      assert (run.Runner.reply = Some "recovered");
      assert (run.Runner.error = None);
      assert (run.Runner.tool_results = [("call-1", "injected", None)]);
      assert (List.rev !callbacks = [("call-1", "injected", None, None)]);
      let session = ok (Store.read ~session_dir:directory ~id) in
      let messages = ok (Context.messages session) in
      assert
        (List.map (fun message -> message.Context.role) messages
         = ["user"; "assistant"; "toolResult"; "assistant"]);
      let tool_message =
        List.find (fun message -> message.Context.role = "toolResult") messages
      in
      assert (tool_message.Context.details = None);
      let text = Yojson.Basic.to_string tool_message.Context.content in
      assert (contains text "injected tool failure");
      assert (contains text "[exit 125]"))

let test_rpc_prompt_model_exit_failure_resets_streaming () =
  (* A nonzero curl exit must surface its status and stderr in the aborted
     settlement, and no user turn may be persisted. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let curl = Filename.concat directory "fake-curl" in
      write curl "#!/bin/sh\nprintf '%s' 'simulated failure' >&2\nexit 22\n";
      Unix.chmod curl 0o755;
      with_env [ ("CURL", Some curl) ] (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"exit-fail" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"exit-fail" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
                  "{\"id\":\"2\",\"type\":\"get_messages\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":true");
          assert
            (contains output
               "\"error\":\"model request failed with status 22: simulated failure\"");
          assert (not (contains output "\"type\":\"message_end\""));
          assert (contains output "\"messages\":[]")))

let test_rpc_prompt_context_failure_resets_streaming () =
  (* A bad-role entry parses, so the prompt starts; the runner's context
     read then fails before any model call. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\ncount=0\n"
         ^ "if [ -f \"$CURL_CALL_COUNT\" ]; then count=$(cat \"$CURL_CALL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_CALL_COUNT\"\n"
         ^ "while [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
         ^ "printf '%s' '" ^ ok_reply ^ "' > \"$out\"\n");
      Unix.chmod curl 0o755;
      with_env [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter) ] (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"bad-context" ~cwd:"/tmp/work")
          in
          write (Store.session_path directory "bad-context")
            ("{\"type\":\"session\",\"version\":3,\"id\":\"bad-context\","
             ^ "\"timestamp\":\"2026-12-21T00:00:00.000Z\",\"cwd\":\"/tmp/work\"}\n"
             ^ "{\"type\":\"message\",\"id\":\"m1\",\"parentId\":null,"
             ^ "\"timestamp\":\"2026-12-21T00:00:00.000Z\","
             ^ "\"message\":{\"role\":42,\"content\":\"hi\",\"timestamp\":0}}\n");
          let output, errors, status =
            run_rpc_commands ~id:"bad-context" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
                  "{\"id\":\"2\",\"type\":\"get_state\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "\"disposition\":\"started\"");
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":true");
          assert (contains output "\"error\":\"message entry has no role\"");
          assert (not (contains output "\"type\":\"message_end\""));
          assert (contains output "\"command\":\"get_state\",\"success\":false");
          assert (contains output "\"error\":\"message entry has no role\"");
          assert (not (Sys.file_exists counter))))

let test_rpc_durable_live_event_boundary () =
  (* Live envelopes are emitted during the prompt, but only durable messages
     and tool results are stored and projected back to the model. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let stream_reply =
        "data: {\"choices\":[{\"delta\":{\"content\":\"durable \"}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"content\":\"reply\"}}]}\n\n"
        ^ "data: [DONE]\n"
      in
      let curl = write_sequence_curl directory [shell_true_response "call-1"; stream_reply] in
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_CALL_COUNT" counter;
      Unix.putenv "CURL_CORRUPT_ON" "";
      Unix.putenv "BOILERPLATE_SANDBOX" fake_sandbox;
      Unix.putenv "BOILERPLATE_MAX_TURNS" "20";
      let id = "boundary" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let _ =
        ok (Store.append_message ~session_dir:directory ~id ~role:"user" ~text:"before")
      in
      let session_file = Store.session_path directory id in
      let before = read_file session_file in
      let output, errors, status =
        run_rpc_commands ~id ~directory ~config
          ~commands:["{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}"]
      in
      assert_clean_exit status;
      assert (errors = "");
      List.iter
        (fun kind -> assert (contains output ("\"type\":\"" ^ kind ^ "\"")))
        ["message_start"; "message_update"; "tool_result"; "message_end";
         "agent_settled"; "response"];
      assert (occurrences output "\"type\":\"agent_settled\"" = 1);
      let after = read_file session_file in
      assert (String.starts_with ~prefix:before after);
      List.iter
        (fun kind ->
          assert (not (contains after ("\"type\":\"" ^ kind ^ "\""))))
        ["message_start"; "message_update"; "tool_result"; "message_end";
         "agent_settled"; "response"];
      let session = ok (Store.read ~session_dir:directory ~id) in
      assert (List.length session.Session.entries = 6);
      let messages = ok (Context.messages session) in
      assert
        (List.map (fun message -> message.Context.role) messages
         = ["user"; "user"; "assistant"; "toolResult"; "assistant"]);
      let replay, replay_errors, replay_status =
        run_rpc_commands ~id ~directory ~config
          ~commands:["{\"id\":\"2\",\"type\":\"get_messages\"}"]
      in
      assert_clean_exit replay_status;
      assert (replay_errors = "");
      assert (contains replay "\"role\":\"toolResult\"");
      assert (contains replay "\"text\":\"durable reply\"");
      assert (occurrences replay "\"type\":\"response\"" = 1);
      List.iter
        (fun kind -> assert (not (contains replay ("\"type\":\"" ^ kind ^ "\""))))
        ["message_start"; "message_update"; "tool_result"; "message_end";
         "agent_settled"];
      ())

let test_rpc_live_event_failure_preserves_durable_history () =
  (* Close the RPC output pipe after message_start. The model update, final
     message, and settlement writes then fail, but durable history must remain
     valid and retain the completed assistant turn. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let release = Filename.concat directory "release-model" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
         ^ "while [ ! -f \"$CURL_RELEASE\" ]; do sleep 0.01; done\n"
         ^ "printf '%s' 'data: {\"choices\":[{\"delta\":{\"content\":\"durable reply\"}}]}\n\n"
         ^ "data: [DONE]\n' > \"$out\"\n");
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_RELEASE" release;
      Unix.putenv "BOILERPLATE_MAX_TURNS" "20";
      let id = "live-failure" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let _ =
        ok (Store.append_message ~session_dir:directory ~id ~role:"user" ~text:"before")
      in
      let session_file = Store.session_path directory id in
      let before = read_file session_file in
      let in_read, in_write = Unix.pipe () in
      let out_read, out_write = Unix.pipe () in
      match Unix.fork () with
      | 0 ->
        (try
           Unix.close out_read;
           Unix.close in_write;
           Unix.dup2 out_write Unix.stdout;
           Unix.close out_write;
           Unix.dup2 in_read Unix.stdin;
           Unix.close in_read;
           Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
           match
             Rpc.serve ~session_dir:directory ~id
               ~provider_model:"local/model-name" ~models_path:config
           with
           | Ok () -> Unix._exit 0
           | Error _ -> Unix._exit 4
         with _ -> Unix._exit 5)
      | pid ->
        Unix.close in_read;
        Unix.close out_write;
        let input = Unix.out_channel_of_descr in_write in
        output_string input "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}\n";
        flush input;
        close_out input;
        let channel = Unix.in_channel_of_descr out_read in
        let first = input_line channel in
        let second = input_line channel in
        assert (contains first "\"type\":\"response\"");
        assert (contains second "\"type\":\"message_start\"");
        close_in channel;
        write release "";
        let _, status = Test_support.wait_for pid in
        assert_clean_exit status;
        let after = read_file session_file in
        assert (String.starts_with ~prefix:before after);
        let session = ok (Store.read ~session_dir:directory ~id) in
        assert (List.length session.Session.entries = 4);
        let messages = ok (Context.messages session) in
        assert
          (List.map (fun message -> message.Context.role) messages
           = ["user"; "user"; "assistant"]);
        List.iter
          (fun kind ->
            assert (not (contains after ("\"type\":\"" ^ kind ^ "\""))))
          ["message_start"; "message_update"; "tool_result"; "message_end";
           "agent_settled"; "response"];
        ())

let test_rpc_tool_loop_partial_session () =
  (* Loop exhaustion leaves the partial turn in the session: one user
     message, 19 tool-call messages and 19 tool results, no assistant reply. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        write_fake_curl directory
          ("{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
           ^ "\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"shell\","
           ^ "\"arguments\":{\"command\":\"true\"}}}]}}]}") 0
      in
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      with_env
        [ ("CURL", Some (Filename.concat directory "fake-curl"));
          ("BOILERPLATE_SANDBOX", Some fake_sandbox) ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"partial" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands_with_env
              ~env:(environment_with [ ("BOILERPLATE_MAX_TURNS", Some "20") ])
              ~id:"partial" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"search\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "\"aborted\":true");
          let output, errors, status =
            run_rpc_commands ~id:"partial" ~directory ~config
              ~commands:[ "{\"id\":\"1\",\"type\":\"get_messages\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"role\":\"user\"" = 1);
          assert (occurrences output "\"role\":\"assistant\"" = 19);
          assert (occurrences output "\"role\":\"toolResult\"" = 19);
          assert (occurrences output "\"toolCall\"" = 19);
          assert (occurrences output "\"content\":\"search\"" = 1)))

let run_main arguments =
  let exe = main_exe () in
  let server_out, server_in, server_err =
    Unix.open_process_args_full exe (Array.of_list (exe :: arguments))
      (Unix.environment ())
  in
  close_out server_in;
  let output = read_all server_out in
  let errors = read_all server_err in
  let status = Unix.close_process_full (server_out, server_in, server_err) in
  status, output, errors

let expect_main_exit arguments expected_code fragment =
  let status, _output, errors = run_main arguments in
  assert (match status with Unix.WEXITED code -> code = expected_code | _ -> false);
  assert (contains errors fragment)

let test_main_cli_argument_parsing () =
  (* Usage errors exit 2; handler errors exit 1. *)
  expect_main_exit ["get-search-content"; "id"; "0"; "1"; "text"; "mode"; "extra"] 1
    "get-search-content accepts ID, offset, limit, find text, and optional find mode";
  expect_main_exit ["get-search-content"; "id"; "-1"] 1
    "expected a non-negative integer";
  expect_main_exit ["get-search-content"; "id"; "abc"] 1
    "expected a non-negative integer";
  expect_main_exit ["compact-auto"; "id"; "-1"] 2 "keep must be a non-negative integer";
  expect_main_exit ["compact-auto"; "id"; "1"; "2"] 2
    "compact-auto accepts at most one keep count";
  expect_main_exit ["--session-dir"] 2 "option '--session-dir' needs an argument";
  expect_main_exit ["bogus-command"] 2 "invalid command or arguments";
  expect_main_exit
    ["rpc"; "--provider-model"; ""; "--models-path"; "x"] 2
    "--provider-model must not be empty";
  expect_main_exit
    ["rpc"; "--provider-model"; "provider/model"; "--models-path"; ""] 2
    "--models-path must not be empty";
  expect_main_exit
    ["rpc"; "--id"; ""; "--provider-model"; "provider/model";
     "--models-path"; "x"] 2 "--id must not be empty";
  expect_main_exit ["run"; "session"; ""; "hello"] 1
    "provider model must not be empty";
  expect_main_exit ["run-tools"; "session"; ""; "hello"] 1
    "provider model must not be empty";
  expect_main_exit ["run-tools"; "--stream"; "session"; ""; "hello"] 1
    "provider model must not be empty"

let expect_main_ok arguments fragment =
  let status, output, errors = run_main arguments in
  assert (match status with Unix.WEXITED 0 -> true | _ -> false);
  assert (errors = "");
  assert (contains output fragment)

let expect_main_exit_zero arguments =
  let status, _output, errors = run_main arguments in
  assert (match status with Unix.WEXITED 0 -> true | _ -> false);
  assert (errors = "")

let test_main_cli_session_commands () =
  with_temp_dir (fun directory ->
      expect_main_ok ["--session-dir"; directory; "new"; "cli"]
        (Filename.concat directory "cli.jsonl");
      expect_main_exit_zero ["--session-dir"; directory; "append"; "cli"; "user"; "hello"; "world"];
      expect_main_exit_zero ["--session-dir"; directory; "continue"; "cli"; "again"];
      expect_main_ok ["--session-dir"; directory; "show"; "cli"] "## user";
      expect_main_ok ["--session-dir"; directory; "show"; "cli"] "hello world";
      expect_main_ok ["--session-dir"; directory; "show"; "--context"; "cli"]
        "# Context cli";
      expect_main_ok ["--session-dir"; directory; "list"] "cli";
      let status, _output, _errors =
        run_main ["--session-dir"; directory; "show"; "missing"]
      in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      let _ = ok (Store.create ~session_dir:directory ~id:"cli-fork" ~cwd:"/tmp/work") in
      let first_id =
        ok (Store.append_message ~session_dir:directory ~id:"cli-fork" ~role:"user"
              ~text:"first")
      in
      let _second_id =
        ok (Store.append_message ~session_dir:directory ~id:"cli-fork" ~role:"user"
              ~text:"second")
      in
      let _third_id =
        ok (Store.append_message ~session_dir:directory ~id:"cli-fork" ~role:"assistant"
              ~text:"reply")
      in
      expect_main_ok
        ["--session-dir"; directory; "fork"; "cli-fork"; first_id; "cli-forked"]
        (Filename.concat directory "cli-forked.jsonl");
      expect_main_exit_zero ["--session-dir"; directory; "rollback"; "cli-forked"; first_id];
      expect_main_exit_zero ["--session-dir"; directory; "compact"; "cli-forked"; first_id; "summary"];
      expect_main_exit_zero ["--session-dir"; directory; "compact-auto"; "cli-fork"])

let test_main_cli_list_creates_missing_session_dir () =
  with_temp_dir (fun directory ->
      let session_dir = Filename.concat directory "nested/sessions" in
      let status, output, errors =
        run_main ["--session-dir"; session_dir; "list"]
      in
      assert_clean_exit status;
      assert (output = "");
      assert (errors = "");
      assert (Sys.is_directory session_dir))

let test_main_cli_session_directory_scope () =
  with_temp_dir (fun directory ->
      let missing = Filename.concat directory "not-created" in
      let status, _output, errors =
        run_main ["--session-dir"; missing; "bogus-command"]
      in
      assert (status = Unix.WEXITED 2);
      assert (contains errors "invalid command or arguments");
      assert (not (Sys.file_exists missing));
      let skills = Filename.concat directory "skills" in
      Unix.mkdir skills 0o755;
      Unix.putenv "BOILERPLATE_SKILLS" skills;
      let status, output, errors =
        run_main ["--session-dir"; missing; "skills-list"]
      in
      assert_clean_exit status;
      assert (output = "");
      assert (errors = "");
      assert (not (Sys.file_exists missing)))

let test_run_tools_stream_prints_deltas_without_duplicate_reply () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let stream_reply =
        "data: {\"choices\":[{\"delta\":{\"content\":\"Hel\"}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"content\":\"lo\"}}]}\n\n"
        ^ "data: [DONE]\n"
      in
      let curl = Filename.concat directory "fake-curl" in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"cli-stream" ~cwd:"/tmp/work")
      in
      with_env [ ("CURL", Some curl); ("BOILERPLATE_MODELS", Some config) ] (fun () ->
          let _ = write_fake_curl directory stream_reply 0 in
          let status, output, errors =
            run_main
              [ "--session-dir"; directory; "run-tools"; "--stream"; "cli-stream";
                "local/model-name"; "go" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (output = "Hello\n");
          assert (occurrences output "Hello" = 1);
          let session = ok (Store.read ~session_dir:directory ~id:"cli-stream") in
          let messages = ok (Context.messages session) in
          assert
            (List.map (fun message -> message.Context.role) messages
             = [ "user"; "assistant" ]);
          assert
            (List.exists
               (fun message ->
                 message.Context.role = "assistant"
                 && contains
                      (Yojson.Basic.to_string message.Context.content) "Hello")
               messages);
          let _ =
            ok
              (Store.create ~session_dir:directory ~id:"cli-stream-after-id"
                 ~cwd:"/tmp/work")
          in
          let status, output, errors =
            run_main
              [ "--session-dir"; directory; "run-tools"; "cli-stream-after-id";
                "--stream"; "local/model-name"; "go" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (output = "Hello\n");
          let status, output, errors =
            run_main
              [ "--session-dir"; directory; "run-tools"; "--stream";
                "cli-stream"; "local/model-name" ]
          in
          assert (match status with Unix.WEXITED 1 -> true | _ -> false);
          assert (output = "");
          assert (contains errors "run-tools --stream requires")))

let run_main_filtered ~exclude arguments =
  let exe = main_exe () in
  let env =
    List.filter
      (fun entry ->
        not
          (List.exists
             (fun prefix -> String.starts_with ~prefix entry)
             exclude))
      (Array.to_list (Unix.environment ()))
    |> Array.of_list
  in
  let server_out, server_in, server_err =
    Unix.open_process_args_full exe (Array.of_list (exe :: arguments)) env
  in
  close_out server_in;
  let output = read_all server_out in
  let errors = read_all server_err in
  let status = Unix.close_process_full (server_out, server_in, server_err) in
  status, output, errors

let test_main_cli_retained_content () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let search_id =
        ok (Search_store.save_search ~query:"q" ~text:"retained search body")
      in
      let fetch_id =
        ok
          (Search_store.save_fetch ~url:"https://example.com"
             ~text:"alpha beta gamma")
      in
      let status, output, errors = run_main ["get-search-results"; search_id] in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "retained search body");
      let status, output, errors =
        run_main ["get-search-content"; fetch_id; "1"; "3"]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (output = "lph\n");
      let status, output, errors =
        run_main ["get-search-content"; fetch_id; "0"; "0"; "BETA"]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "Showing matches 1-1 of 1.");
      assert (contains output "position 6: beta");
      let status, output, errors =
        run_main ["get-search-content"; fetch_id; "1"; "1"; "BETA"]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (output = "No matches in requested range (offset 1, total 1).\n");
      let status, output, errors =
        run_main
          ["get-search-content"; fetch_id; "0"; "0"; "BETA"; "exact"]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (output = "Content not found.\n"))

let test_main_cli_required_model_errors () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_CONFIG" "";
      let exclude = ["BOILERPLATE_MODEL="; "BOILERPLATE_MODELS="] in
      let status, _output, errors =
        run_main_filtered ~exclude
          ["rpc"; "--session-dir"; directory; "--id"; "required"]
      in
      assert (status = Unix.WEXITED 1);
      assert (contains errors "no default model configured");
      let status, _output, errors =
        run_main_filtered ~exclude
          ["rpc"; "--session-dir"; directory; "--id"; "required";
           "--provider-model"; "provider/model"]
      in
      assert (status = Unix.WEXITED 1);
      assert (contains errors "no model registry configured"))

let test_main_prompt_file_errors_reach_all_run_commands () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let missing = Filename.concat directory "missing-prompt.md" in
      with_env
        [ ("BOILERPLATE_MODELS", Some config);
          ("BOILERPLATE_SYSTEM_PROMPT_FILE", Some missing) ]
        (fun () ->
          List.iter
            (fun command ->
              let status, output, errors =
                run_main (["--session-dir"; directory] @ command)
              in
              assert (status = Unix.WEXITED 1);
              assert (output = "");
              assert (contains errors "missing-prompt.md"))
            [ ["run"; "demo"; "provider/model"; "hello"];
              ["run-tools"; "demo"; "provider/model"; "hello"];
              ["run-tools"; "--stream"; "demo"; "provider/model"; "hello"] ]))

let test_main_cli_skills_memory_defaults () =
  (* Absent and empty BOILERPLATE_SKILLS/BOILERPLATE_MEMORY values resolve
     relative to the agent's working directory. *)
  with_temp_dir (fun directory ->
      let skills = Filename.concat directory "skills" in
      Unix.mkdir skills 0o755;
      let demo = Filename.concat skills "demo" in
      Unix.mkdir demo 0o755;
      let channel = open_out_bin (Filename.concat demo "SKILL.md") in
      output_string channel "skill text";
      close_out channel;
      let memory = Filename.concat directory "memory" in
      Unix.mkdir memory 0o755;
      let channel = open_out_bin (Filename.concat memory "MEMORY.md") in
      output_string channel "memory text";
      close_out channel;
      let expect_ok arguments fragment =
        let check run =
          let status, output, errors = run arguments in
          assert (match status with Unix.WEXITED 0 -> true | _ -> false);
          assert (errors = "");
          assert (contains output fragment)
        in
        check
          (run_main_filtered
             ~exclude:["BOILERPLATE_SKILLS="; "BOILERPLATE_MEMORY="]);
        Unix.putenv "BOILERPLATE_SKILLS" "";
        Unix.putenv "BOILERPLATE_MEMORY" "";
        check run_main
      in
      let previous_cwd = Sys.getcwd () in
      Unix.chdir directory;
      Fun.protect ~finally:(fun () -> Unix.chdir previous_cwd) (fun () ->
          expect_ok ["skills-list"] "demo";
          expect_ok ["skill"; "demo"] "skill text";
          expect_ok ["memory"; "MEMORY.md"] "memory text"))

let test_main_cli_skills_memory_import () =
  with_temp_dir (fun directory ->
      let skills = Filename.concat directory "skills" in
      Unix.mkdir skills 0o755;
      let demo = Filename.concat skills "demo" in
      Unix.mkdir demo 0o755;
      let channel = open_out_bin (Filename.concat demo "SKILL.md") in
      output_string channel "skill text";
      close_out channel;
      let memory = Filename.concat directory "memory" in
      Unix.mkdir memory 0o755;
      let channel = open_out_bin (Filename.concat memory "MEMORY.md") in
      output_string channel "memory text";
      close_out channel;
      Unix.putenv "BOILERPLATE_SKILLS" skills;
      Unix.putenv "BOILERPLATE_MEMORY" memory;
      expect_main_ok ["skills-list"] "demo";
      expect_main_ok ["skill"; "demo"] "skill text";
      let status, _output, _errors = run_main ["skill"; "missing"] in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      expect_main_ok ["memory"; "MEMORY.md"] "memory text";
      let status, _output, _errors = run_main ["memory"; "../secret"] in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      let pi_dir = Filename.concat directory "pi" in
      let imported_dir = Filename.concat directory "imported" in
      let source_path =
        ok (Store.create ~session_dir:pi_dir ~id:"pi" ~cwd:"/tmp/pi-work")
      in
      let _ =
        ok (Store.append_message ~session_dir:pi_dir ~id:"pi" ~role:"user"
              ~text:"from pi")
      in
      expect_main_ok
        ["--session-dir"; imported_dir; "import-pi"; source_path; "imported"]
        (Filename.concat imported_dir "imported.jsonl"))

let test_rpc_max_turns_env () =
  (* BOILERPLATE_MAX_TURNS bounds the loop: with 3 turns, two tool
     executions run, the third model call hits the guard, and the error
     names the configured limit. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = write_sequence_curl directory [ shell_true_response "call-1" ] in
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      with_env
        [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
          ("BOILERPLATE_SANDBOX", Some fake_sandbox);
          ("BOILERPLATE_MAX_TURNS", Some "3") ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"max-turns" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"max-turns" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"go\"}";
                  "{\"id\":\"2\",\"type\":\"get_state\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"tool_result\"" = 2);
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":true");
          assert (contains output "\"error\":\"tool loop exceeded 3 model turns\"");
          assert (contains output "\"isStreaming\":false");
          let channel = open_in_bin counter in
          let calls =
            Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
                int_of_string (String.trim (really_input_string channel (in_channel_length channel))))
          in
          assert (calls = 3)))

let test_rpc_max_turns_invalid () =
  (* An invalid BOILERPLATE_MAX_TURNS settles the prompt aborted before any
     model call runs. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = write_sequence_curl directory [ ok_reply ] in
      with_env
        [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
          ("BOILERPLATE_MAX_TURNS", Some "abc") ]
        (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"bad-turns" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"bad-turns" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":true");
          assert (contains output "BOILERPLATE_MAX_TURNS must be a positive integer");
          assert (not (Sys.file_exists counter))))

let test_rpc_prompt_tool_loop_exhaustion_resets_streaming () =
  (* A model that always requests a tool call must hit the 20-turn guard;
     the prompt settles once with aborted:true and clears prompt_active. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "curl-count" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\nout=\ncount=0\n"
         ^ "if [ -f \"$CURL_CALL_COUNT\" ]; then count=$(cat \"$CURL_CALL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_CALL_COUNT\"\n"
         ^ "while [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
         ^ "printf '%s' '"
         ^ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\","
         ^ "\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"shell\","
         ^ "\"arguments\":{\"command\":\"true\"}}}]}}]}' > \"$out\"\n");
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_CALL_COUNT" counter;
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      with_env [("BOILERPLATE_SANDBOX", Some fake_sandbox)] (fun () ->
          let _ =
            ok (Store.create ~session_dir:directory ~id:"loop" ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands_with_env
              ~env:(environment_with [ ("BOILERPLATE_MAX_TURNS", Some "20") ])
              ~id:"loop" ~directory ~config
              ~commands:
                [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"search\"}";
                  "{\"id\":\"2\",\"type\":\"get_state\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (occurrences output "\"type\":\"tool_result\"" = 19);
          assert (occurrences output "\"type\":\"agent_settled\"" = 1);
          assert (contains output "\"aborted\":true");
          assert (contains output "\"error\":\"tool loop exceeded 20 model turns\"");
          assert (not (contains output "\"type\":\"message_end\""));
          assert (contains output "\"isStreaming\":false");
          assert
            (index_of output "\"type\":\"tool_result\""
             < index_of output "\"type\":\"agent_settled\"");
          assert
            (index_of output "\"type\":\"agent_settled\""
             < index_of output "\"error\":\"tool loop exceeded 20 model turns\""
             && index_of output "\"error\":\"tool loop exceeded 20 model turns\""
                < index_of output "\"command\":\"get_state\"");
          let channel = open_in_bin counter in
          let calls =
            Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
                int_of_string (String.trim (really_input_string channel (in_channel_length channel))))
          in
          assert (calls = 20)))

let test_rpc_get_messages_invalid_entry () =
  (* A session file that parses but holds a message with a non-string role
     must fail both get_state and get_messages because context projection is invalid. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"bad-entry" ~cwd:"/tmp/work")
      in
      write (Store.session_path directory "bad-entry")
        ("{\"type\":\"session\",\"version\":3,\"id\":\"bad-entry\","
         ^ "\"timestamp\":\"2026-12-21T00:00:00.000Z\",\"cwd\":\"/tmp/work\"}\n"
         ^ "{\"type\":\"message\",\"id\":\"m1\",\"parentId\":null,"
         ^ "\"timestamp\":\"2026-12-21T00:00:00.000Z\","
         ^ "\"message\":{\"role\":42,\"content\":\"hi\",\"timestamp\":0}}\n");
      let output, errors, status =
        run_rpc_commands ~id:"bad-entry" ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"get_state\"}";
              "{\"id\":\"2\",\"type\":\"get_messages\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"get_state\",\"success\":false");
      assert (contains output "\"command\":\"get_messages\",\"success\":false");
      assert (contains output "\"error\":\"message entry has no role\""))

let test_rpc_get_state_provider_model_fallback () =
  (* A provider_model with no slash, or with an empty provider or model
     component, reports unknown values instead of failing get_state. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ =
        ok (Store.create ~session_dir:directory ~id:"fallback" ~cwd:"/tmp/work")
      in
      List.iter
        (fun provider_model ->
          let output, errors, status =
            run_rpc_commands_with_provider ~provider_model ~id:"fallback" ~directory
              ~config
              ~commands:[ "{\"id\":\"1\",\"type\":\"get_state\"}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "\"command\":\"get_state\",\"success\":true");
          assert (contains output "\"provider\":\"unknown\",\"modelId\":\"unknown\""))
        [ "no-slash"; "/"; "provider/"; "/model" ])

let test_rpc_client_unconfigured_model_error () =
  (* A model missing from the configuration aborts the prompt server-side;
     the client must report that as Error rather than returning the transcript. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let _ = write_fake_curl directory ok_reply 0 in
      Unix.putenv "BOILERPLATE_BIN" (main_exe ());
      let _ = ok (Store.create ~session_dir:directory ~id:"client-allow" ~cwd:"/tmp/work") in
      match
        Rpc.client ~session_dir:directory ~id:"client-allow"
          ~provider_model:"local/unknown-model" ~models_path:config
          ~prompt:"hello"
      with
      | Error error ->
        assert (contains error "model is not present in the provider configuration")
      | Ok _ -> failwith "client accepted an unconfigured model")

let test_rpc_client_missing_models_error () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_BIN" (main_exe ());
      let _ =
        ok (Store.create ~session_dir:directory ~id:"client-missing" ~cwd:"/tmp/work")
      in
      match
        Rpc.client ~session_dir:directory ~id:"client-missing"
          ~provider_model:"local/model-name"
          ~models_path:(Filename.concat directory "missing-models.json")
          ~prompt:"hello"
      with
      | Error error -> assert (contains error (Unix.error_message Unix.ENOENT))
      | Ok _ -> failwith "client accepted a prompt with a missing models file")

(* Exception-path tests run before test_rpc_tool_prompt so they are exercised
   even where that test's reranker dependency is unavailable. *)


let test_default_turn_limit_ignores_ambient_setting () =
  Unix.putenv "BOILERPLATE_MAX_TURNS" "3";
  test_run_tools_loop_exhaustion_exits_one ();
  test_rpc_prompt_tool_loop_exhaustion_resets_streaming ()

let test_rpc_multi_content_details () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nargs=\"$@\"\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncase \"$args\" in\n  *\"/v1/chat/completions\"*)\n    count=0\n    if [ -f \"$CURL_MODEL_COUNT\" ]; then count=$(cat \"$CURL_MODEL_COUNT\"); fi\n    count=$((count + 1))\n    printf '%s' \"$count\" > \"$CURL_MODEL_COUNT\"\n    if [ \"$count\" -eq 1 ]; then\n      printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"call-1\",\"function\":{\"name\":\"web_search\",\"arguments\":{\"queries\":[\"first\",\"second\"],\"provider\":[\"searxng\",\"mwmbl\"],\"includeContent\":true}}}]}}]}' > \"$out\"\n    else\n      printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"final reply\"}}]}' > \"$out\"\n    fi\n    ;;\n  *mwmbl.org*)\n    case \"$args\" in\n      *q=second*) exit 7 ;;\n      *) printf '%s' '{\"results\":[{\"title\":\"First mwmbl\",\"url\":\"https://93.184.216.35/first-mwmbl\",\"content\":\"first mwmbl\"}]}' > \"$out\" ;;\n    esac\n    ;;\n  *\"/search\"*)\n    case \"$args\" in\n      *q=second*)\n        printf '%s' '{\"results\":[{\"title\":\"Second searxng\",\"url\":\"http://127.0.0.1/\",\"content\":\"second\"}]}' > \"$out\" ;;\n      *)\n        printf '%s' '{\"results\":[{\"title\":\"First searxng\",\"url\":\"https://93.184.216.34/first-searxng\",\"content\":\"first searxng\"}]}' > \"$out\" ;;\n    esac\n    ;;\n  *)\n    printf '%s' '<html><body><p>Fetched content</p></body></html>' > \"$out\" ;;\nesac\n";
      Unix.chmod curl 0o755;
      with_env
        [("CURL", Some curl);
         ("CURL_MODEL_COUNT", Some (Filename.concat directory "model-count"));
         ("BOILERPLATE_SEARCH_URL", Some "http://127.0.0.1:9/search");
         ("BOILERPLATE_SEARCH_CACHE", Some (Filename.concat directory "cache"));
         ("SEARCH_STATS_PATH", Some (Filename.concat directory "stats.jsonl"));
         ("BOILERPLATE_RERANK_URL", Some "");
         ("BOILERPLATE_MAX_TURNS", Some "20")]
        (fun () ->
          let _ =
            ok
              (Store.create ~session_dir:directory ~id:"rpc-multi-content"
                 ~cwd:"/tmp/work")
          in
          let output, errors, status =
            run_rpc_commands ~id:"rpc-multi-content" ~directory ~config
              ~commands:
                ["{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"search\"}"]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "final reply");
          assert (occurrences output "\"type\":\"tool_result\"" = 1);
          let field name json =
            match json with
            | `Assoc fields -> List.assoc_opt name fields
            | _ -> None
          in
          let list_field name json =
            match field name json with
            | Some (`List values) -> values
            | _ -> failwith ("expected JSON array field: " ^ name)
          in
          let string_field name json =
            match field name json with
            | Some (`String value) -> value
            | _ -> failwith ("expected JSON string field: " ^ name)
          in
          let event_line =
            match
              List.find_opt
                (fun line ->
                  contains line "\"type\":\"tool_result\""
                  && contains line "\"toolCallId\":\"call-1\"")
                (String.split_on_char '\n' output)
            with
            | Some line -> line
            | None -> failwith "missing multi-content tool result"
          in
          let event = Yojson.Basic.from_string event_line in
          let details =
            match field "details" event with
            | Some details -> details
            | None -> failwith "multi-content tool result has no details"
          in
          assert (match field "responseId" details with
                  | Some (`String _) -> true | _ -> false);
          assert (match field "fetchId" details with
                  | Some (`String _) -> true | _ -> false);
          let queries = list_field "queries" details in
          assert (List.length queries = 2);
          let first = List.nth queries 0 in
          let second = List.nth queries 1 in
          assert (string_field "query" first = "first");
          assert (string_field "query" second = "second");
          assert (list_field "providers" first =
                    [`String "mwmbl"; `String "searxng"]);
          let result_urls entry =
            List.map (fun result -> string_field "url" result)
              (list_field "results" entry)
          in
          let first_url = "https://93.184.216.34/first-searxng" in
          let other_first_url = "https://93.184.216.35/first-mwmbl" in
          let second_url = "http://127.0.0.1/" in
          assert (result_urls first = [first_url; other_first_url]);
          assert (result_urls second = [second_url]);
          let fetches entry =
            match field "fetches" entry with
            | Some fetches -> fetches
            | None -> failwith "query has no fetch details"
          in
          let fetch_urls fetches =
            List.map (fun url -> string_field "url" url)
              (list_field "urls" fetches)
          in
          let first_fetches = fetches first in
          let second_fetches = fetches second in
          assert (fetch_urls first_fetches = [first_url; other_first_url]);
          assert (fetch_urls second_fetches = [second_url]);
          assert (match field "responseId" first_fetches with
                  | Some (`String _) -> true | _ -> false);
          assert (field "responseId" second_fetches = Some `Null);
          let second_fetch = List.hd (list_field "urls" second_fetches) in
          (match field "error" second_fetch with
           | Some (`String error) -> assert (contains error "non-public")
           | _ -> failwith "failed fetch has no per-url error"));
      ())

let test_main_cli_context_edit_mutations () =
  with_temp_dir (fun directory ->
      let id = "cli-edit" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let target =
        ok (Store.append_message ~session_dir:directory ~id ~role:"user" ~text:"original")
      in
      let session_path = Store.session_path directory id in
      let replacement = Filename.concat directory "replacement.json" in
      write replacement "{\"content\":\"edited\"}\n";
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "context-edit"; id; target; replacement]
      in
      assert_clean_exit status;
      assert (errors = "");
      let edit_id = String.trim output in
      assert (edit_id <> "");
      let session = ok (Store.read ~session_dir:directory ~id) in
      let last = List.hd (List.rev session.Session.entries) in
      assert (last.Session.id = Some edit_id);
      assert (last.Session.kind = "context_edit");
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "context-edit"; id; target; "--delete"]
      in
      assert_clean_exit status;
      assert (errors = "");
      let delete_id = String.trim output in
      let session = ok (Store.read ~session_dir:directory ~id) in
      let last = List.hd (List.rev session.Session.entries) in
      assert (last.Session.id = Some delete_id);
      assert (ok (Context.messages session) = []);
      let trailing = Filename.concat directory "trailing.json" in
      write trailing "{\"content\":\"one\"} {\"content\":\"two\"}\n";
      let before = read_file session_path in
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "context-edit"; id; target; trailing]
      in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert (output = "");
      assert (errors <> "");
      assert (read_file session_path = before);
      let scalar = Filename.concat directory "scalar.json" in
      write scalar "\"not-an-object\"\n";
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "context-edit"; id; target; scalar]
      in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert (output = "");
      assert (contains errors "context_edit replacement must be an object or null");
      assert (read_file session_path = before))

let test_main_cli_branch_summary_and_custom_message () =
  with_temp_dir (fun directory ->
      let id = "cli-custom" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let session_path = Store.session_path directory id in
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "branch-summary"; id; "branch"; "summary"; "words"]
      in
      assert_clean_exit status;
      assert (errors = "");
      let summary_id = String.trim output in
      let session = ok (Store.read ~session_dir:directory ~id) in
      let last = List.hd (List.rev session.Session.entries) in
      assert (last.Session.id = Some summary_id);
      assert (last.Session.kind = "branch_summary");
      (match Session.json last with
       | `Assoc fields ->
         assert (List.assoc_opt "summary" fields = Some (`String "branch summary words"))
       | _ -> failwith "branch summary is not an object");
      let before = read_file session_path in
      let status, output, errors =
        run_main ["--session-dir"; directory; "branch-summary"; id; ""]
      in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert (output = "");
      assert (contains errors "branch summary is empty");
      assert (read_file session_path = before);
      let status, _output, _errors =
        run_main ["--session-dir"; directory; "branch-summary"; id]
      in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert (read_file session_path = before);
      let content_file = Filename.concat directory "content.json" in
      write content_file "{\"nested\":[1,true,null]}\n";
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "custom-message"; id; content_file]
      in
      assert_clean_exit status;
      assert (errors = "");
      let custom_id = String.trim output in
      let session = ok (Store.read ~session_dir:directory ~id) in
      let last = List.hd (List.rev session.Session.entries) in
      assert (last.Session.id = Some custom_id);
      assert (last.Session.kind = "custom_message");
      let expected = `Assoc ["nested", `List [`Int 1; `Bool true; `Null]] in
      (match Session.json last with
       | `Assoc fields -> assert (List.assoc_opt "content" fields = Some expected)
       | _ -> failwith "custom message is not an object");
      let scalar_file = Filename.concat directory "content-scalar.json" in
      write scalar_file "42\n";
      let status, _output, errors =
        run_main
          ["--session-dir"; directory; "custom-message"; id; scalar_file]
      in
      assert_clean_exit status;
      assert (errors = "");
      let trailing = Filename.concat directory "content-trailing.json" in
      write trailing "null null\n";
      let before = read_file session_path in
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "custom-message"; id; trailing]
      in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert (output = "");
      assert (errors <> "");
      assert (read_file session_path = before);
      let status, output, errors =
        run_main
          ["--session-dir"; directory; "custom-message"; id;
           Filename.concat directory "missing.json"]
      in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert (output = "");
      assert (errors <> "");
      assert (read_file session_path = before))

let run_main_with_input ?(env=Unix.environment ()) input arguments =
  let exe = main_exe () in
  let server_out, server_in, server_err =
    Unix.open_process_args_full exe (Array.of_list (exe :: arguments)) env
  in
  output_string server_in input;
  close_out server_in;
  let output = read_all_exact server_out in
  let errors = read_all_exact server_err in
  let status = Unix.close_process_full (server_out, server_in, server_err) in
  status, output, errors

let test_rpc_nonblocking_read_preserves_descriptor_mode () =
  with_temp_dir (fun directory ->
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *release*) printf x ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let connection =
            ok
              (Rpc.open_connection ~session_dir:directory ~id:"descriptor-mode"
                 ~provider_model:"local/model-name" ~models_path:"unused")
          in
          let fd = Rpc.output_fd connection in
          Unix.set_nonblock fd;
          Fun.protect
            ~finally:(fun () ->
              Unix.clear_nonblock fd;
              ignore (Rpc.close_connection connection))
            (fun () ->
              assert (ok (Rpc.read_line_nonblocking connection) = `Would_block);
              let result = ref `Pending in
              let started = ref false in
              let thread =
                Thread.create
                  (fun () ->
                    started := true;
                    result :=
                      try `Read (Unix.read fd (Bytes.create 1) 0 1) with
                      | Unix.Unix_error (error, _, _) -> `Error error)
                  ()
              in
              while not !started do Thread.yield () done;
              let deadline = Unix.gettimeofday () +. 1. in
              let rec wait_for_result () =
                match !result with
                | `Pending when Unix.gettimeofday () < deadline ->
                  Thread.delay 0.01;
                  wait_for_result ()
                | _ -> ()
              in
              wait_for_result ();
              let completed_before_release = !result <> `Pending in
              ok
                (Rpc.send_request connection
                   (`Assoc ["type", `String "release"]));
              Thread.join thread;
              assert completed_before_release;
              assert (match !result with `Error Unix.EAGAIN -> true | _ -> false))))

let test_rpc_persistent_connection_api () =
  with_temp_dir (fun directory ->
      let script =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"n\":1}}' ;;\n    *get_messages*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_messages\",\"success\":true,\"data\":{\"messages\":[]}}' ;;\n  esac\ndone\n"
      in
      with_fake_server script (fun () ->
          let connection =
            ok
              (Rpc.open_connection ~session_dir:directory ~id:"persistent"
                 ~provider_model:"local/model-name"
                 ~models_path:(Filename.concat directory "models.json"))
          in
          ok (Rpc.send_request connection (`Assoc ["type", `String "get_state"]));
          (match ok (Rpc.read_line connection) with
           | Some line -> assert (contains line "\"command\":\"get_state\"")
           | None -> failwith "persistent connection reached EOF too early");
          ok
            (Rpc.send_request connection
               (`Assoc ["type", `String "get_messages"]));
          (match ok (Rpc.read_line connection) with
           | Some line -> assert (contains line "\"command\":\"get_messages\"")
           | None -> failwith "persistent connection lost its second response");
          ok (Rpc.close_connection connection);
          ok (Rpc.close_connection connection)));
  with_temp_dir (fun directory ->
      let script =
        write_fake_server directory
          "#!/bin/sh\nIFS= read -r line\nprintf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{}}'\n"
      in
      with_fake_server script (fun () ->
          let connection =
            ok
              (Rpc.open_connection ~session_dir:directory ~id:"eof"
                 ~provider_model:"local/model-name"
                 ~models_path:(Filename.concat directory "models.json"))
          in
          ok (Rpc.send_request connection (`Assoc ["type", `String "get_state"]));
          (match ok (Rpc.read_line connection) with
           | Some _ -> ()
           | None -> failwith "missing response before EOF");
          assert (ok (Rpc.read_line connection) = None);
          ok (Rpc.close_connection connection)))

let test_rpc_rollback_and_context_edit_commands () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "rpc-mutations" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let target =
        ok (Store.append_message ~session_dir:directory ~id ~role:"user"
              ~text:"original")
      in
      let edit =
        Printf.sprintf
          "{\"id\":\"edit\",\"type\":\"context_edit\",\"targetId\":\"%s\",\"replacement\":{\"content\":\"edited\"}}"
          target
      in
      let bad_edit =
        Printf.sprintf
          "{\"id\":\"bad-edit\",\"type\":\"context_edit\",\"targetId\":\"%s\",\"replacement\":42}"
          target
      in
      let rollback =
        Printf.sprintf
          "{\"id\":\"rollback\",\"type\":\"rollback\",\"targetId\":\"%s\"}"
          target
      in
      let output, errors, status =
        run_rpc_commands ~id ~directory ~config
          ~commands:
            [ "{\"id\":\"bad-rollback\",\"type\":\"rollback\",\"targetId\":\"\"}";
              edit; bad_edit; rollback ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"command\":\"rollback\",\"success\":false");
      assert (contains output "\"command\":\"context_edit\",\"success\":false");
      assert (contains output "\"command\":\"context_edit\",\"success\":true");
      assert (contains output "\"command\":\"rollback\",\"success\":true");
      assert (occurrences output "\"entryId\"" = 2);
      let session = ok (Store.read ~session_dir:directory ~id) in
      let kinds = List.map (fun entry -> entry.Session.kind) session.Session.entries in
      assert (List.mem "context_edit" kinds);
      assert (List.mem "custom" kinds))

let test_rpc_compact_command () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "rpc-compact" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      List.iter
        (fun (role, text) ->
          let _ =
            ok (Store.append_message ~session_dir:directory ~id ~role ~text)
          in
          ())
        ["user", "first"; "assistant", "answer one"; "user", "second";
         "assistant", "answer two"; "user", "third"];
      let output, errors, status =
        run_rpc_commands ~id ~directory ~config
          ~commands:
            [ "{\"id\":\"bad\",\"type\":\"compact\",\"keepUserTurns\":-1}";
              "{\"id\":\"null\",\"type\":\"compact\",\"keepUserTurns\":null}";
              "{\"id\":\"string\",\"type\":\"compact\",\"keepUserTurns\":\"1\"}";
              "{\"id\":\"float\",\"type\":\"compact\",\"keepUserTurns\":1.5}";
              "{\"id\":\"good\",\"type\":\"compact\",\"keepUserTurns\":1}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert
        (occurrences output "\"command\":\"compact\",\"success\":false" = 4);
      assert (contains output "non-negative integer keepUserTurns");
      assert (contains output "\"command\":\"compact\",\"success\":true");
      assert (contains output "\"entryId\":");
      let session = ok (Store.read ~session_dir:directory ~id) in
      assert
        (List.exists (fun entry -> entry.Session.kind = "compaction")
           session.Session.entries))

let test_rpc_automatic_compaction_event () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "auto-compact-models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\",\"contextWindow\":100}]}}}";
      let _ =
        write_fake_curl directory
          "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok reply\",\"reasoning_content\":\"rpc reasoning\"}}]}"
          0
      in
      let curl = Filename.concat directory "fake-curl" in
      let id = "rpc-auto-compact" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      List.iteri
        (fun index (role, text) ->
          let _ =
            ok
              (Store.append_message ~session_dir:directory ~id ~role
                 ~text:(text ^ String.make 240 (Char.chr (Char.code 'a' + index))))
          in
          ())
        ["user", "first"; "assistant", "answer one"; "user", "second";
         "assistant", "answer two"; "user", "third"];
      let env =
        environment_with
          [ "CURL", Some curl;
            "BOILERPLATE_AUTO_COMPACT", Some "true";
            "BOILERPLATE_AUTO_COMPACT_PERCENT", Some "50";
            "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS", Some "1" ]
      in
      let output, errors, status =
        run_rpc_commands_with_env ~env ~id ~directory ~config
          ~commands:[ "{\"id\":\"prompt\",\"type\":\"prompt\",\"message\":\"go\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "\"type\":\"context_compacted\"");
      assert (contains output "\"keepUserTurns\":1");
      assert (contains output "\"beforeMessages\":");
      assert (contains output "\"afterMessages\":");
      assert (contains output "\"type\":\"thinking_update\"");
      assert (contains output "rpc reasoning");
      let compacted = index_of output "\"type\":\"context_compacted\"" in
      let thinking = index_of output "\"type\":\"thinking_update\"" in
      let settled = index_of output "\"type\":\"agent_settled\"" in
      assert (compacted >= 0 && thinking >= 0 && settled > compacted && settled > thinking);
      let raw = read_file (Store.session_path directory id) in
      assert (contains raw "\"reasoning_content\":\"rpc reasoning\"");
      let session = ok (Store.read ~session_dir:directory ~id) in
      assert
        (List.exists (fun entry -> entry.Session.kind = "compaction")
           session.Session.entries))

let test_rpc_prompt_rejects_version_one_before_start () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let counter = Filename.concat directory "model-called" in
      let curl = Filename.concat directory "fake-curl" in
      write curl "#!/bin/sh\nprintf called > \"$CURL_CALL_COUNT\"\nexit 0\n";
      Unix.chmod curl 0o755;
      write (Filename.concat directory "v1.jsonl")
        "{\"type\":\"session\",\"version\":1,\"id\":\"v1\",\"timestamp\":\"2026-12-22T00:00:00.000Z\",\"cwd\":\"/tmp/work\"}\n";
      with_env [("CURL", Some curl); ("CURL_CALL_COUNT", Some counter)] (fun () ->
          let output, errors, status =
            run_rpc_commands ~id:"v1" ~directory ~config
              ~commands:
                [ "{\"id\":\"p\",\"type\":\"prompt\",\"message\":\"hello\"}";
                  "{\"id\":\"compact-v1\",\"type\":\"compact\",\"keepUserTurns\":null}" ]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert
            (contains output
               "version 1 sessions must be migrated with import-pi before mutation");
          assert (contains output "\"command\":\"prompt\",\"success\":false");
          assert (contains output "\"command\":\"compact\",\"success\":false");
          assert (not (contains output "disposition"));
          assert (not (contains output "message_start"));
          assert (not (contains output "agent_settled"));
          assert (not (Sys.file_exists counter))))

let test_terminal_creates_missing_session () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let session_dir = Filename.concat directory "nested/sessions" in
      Unix.putenv "BOILERPLATE_BIN" (main_exe ());
      let status, output, errors =
        run_main_with_input "/state\n/quit\n"
          ["--session-dir"; session_dir; "terminal"; "--id"; "demo";
           "--provider-model"; "local/model-name";
           "--models-path"; config]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "session: demo");
      assert
        (contains output ("file: " ^ Store.session_path session_dir "demo"));
      assert (contains output "model: local/model-name");
      assert (contains output "prompt active: false");
      assert (contains output "token streaming: enabled");
      assert (contains output "prompt tokens: 0");
      assert (contains output "cache hit rate: n/a");
      assert (not (contains output "\"sessionId\""));
      assert (Sys.is_directory session_dir);
      assert (Sys.file_exists (Store.session_path session_dir "demo"));
      assert (Sys.is_directory (Store.workspace_path session_dir "demo")))

let test_terminal_repl_commands_and_delta_display () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let replacement = Filename.concat directory "replacement.json" in
      let trailing = Filename.concat directory "trailing.json" in
      write replacement "{\"content\":\"edited\"}\n";
      write trailing "{\"content\":\"one\"} {\"content\":\"two\"}\n";
      let request_log = Filename.concat directory "requests.jsonl" in
      let server =
        write_fake_server directory
          ("#!/bin/sh\nwhile IFS= read -r line; do\n"
           ^ "  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n"
           ^ "  case \"$line\" in\n"
           ^ "    *prompt*)\n"
           ^ "      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true,\"data\":{\"disposition\":\"started\"}}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"message_start\"}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Hel\"}]}}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"lo\"}]}}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Hello\"}]}}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n"
           ^ "      ;;\n"
           ^ "    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"state\":true}}' ;;\n"
           ^ "    *get_messages*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_messages\",\"success\":true,\"data\":{\"messages\":[]}}' ;;\n"
           ^ "    *rollback*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"rollback\",\"success\":true,\"data\":{\"entryId\":\"rollback-id\"}}' ;;\n"
           ^ "    *context_edit*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"context_edit\",\"success\":true,\"data\":{\"entryId\":\"edit-id\"}}' ;;\n"
           ^ "  esac\ndone\n")
      in
      with_fake_server server (fun () ->
          Unix.putenv "RPC_REQUEST_LOG" request_log;
          let input =
            "/state\n/messages\n/rollback target\n/context-edit target "
            ^ replacement
            ^ "\n/context-edit --delete target\n/help\n/bogus\n/state extra\n/context-edit target "
            ^ trailing
            ^ "\nhello\n/quit\n"
          in
          let status, output, errors =
            run_main_with_input input
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (contains output "state: true");
          assert (contains output "No messages.");
          assert (not (contains output "\"state\":true"));
          assert (not (contains output "\"messages\":[]"));
          assert (contains output "rollback-id");
          assert (occurrences output "edit-id" = 2);
          assert (contains output "/context-edit");
          assert (contains output "Ctrl-C - cancel the current generation");
          assert (occurrences output "Hello" = 1);
          assert (contains errors "unknown terminal command");
          assert (contains errors "invalid arguments");
          let requests = read_file request_log in
          assert (occurrences requests "\"type\":\"prompt\"" = 1);
          assert (contains requests "\"id\":\"terminal-1\"");
          assert (not (contains requests "terminal-2"));
          assert (occurrences requests "\"type\":\"context_edit\"" = 2);
          assert (occurrences requests "\"type\":\"get_state\"" = 2)))

let test_terminal_todo_command () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"todoCount\":2,\"todoItems\":[{\"todoId\":\"todo-1\",\"status\":\"pending\",\"text\":\"Open task\",\"sequence\":1},{\"todoId\":\"todo-2\",\"status\":\"in_progress\",\"text\":\"Active task\",\"sequence\":2},{\"todoId\":\"todo-3\",\"status\":\"completed\",\"text\":\"Done task\",\"sequence\":3},{\"todoId\":\"todo-4\",\"status\":\"cancelled\",\"text\":\"Hidden task\",\"sequence\":4}]}}' ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "/todo extra\n/todo\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal-todo";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (contains errors "invalid arguments for /todo");
          assert (contains output "- [pending] todo-1: Open task");
          assert (contains output "- [in_progress] todo-2: Active task");
          assert (contains output "- [completed] todo-3: Done task");
          assert (not (contains output "Hidden task"))))

let test_terminal_subagents_command () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *get_subagents*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_subagents\",\"success\":true,\"data\":{\"children\":[{\"id\":\"abc123\",\"phase\":\"tool\",\"lastTool\":\"shell\",\"lastText\":\"\"}]}}' ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "/subagents\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal-subagents";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          let child_lines =
            output |> String.split_on_char '\n'
            |> List.filter (fun line -> contains line "abc123:")
          in
          assert (List.length child_lines = 1);
          assert (contains (List.hd child_lines) "abc123: tool (tool shell)")))

let test_terminal_readable_state_and_messages () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionId\":\"demo\",\"sessionFile\":\"/tmp/demo.jsonl\",\"systemPromptSource\":\"replacement=/tmp/system.md\",\"systemPromptDetails\":[{\"kind\":\"replacement\",\"path\":\"/tmp/system.md\"}],\"model\":{\"provider\":\"local\",\"modelId\":\"model\",\"profile\":\"routine\",\"thinking\":\"medium\"},\"profile\":\"routine\",\"thinking\":\"medium\",\"lastModel\":{\"provider\":\"local\",\"modelId\":\"model\",\"profile\":\"routine\",\"thinking\":\"high\"},\"isStreaming\":false,\"tokenStreaming\":true,\"promptTokens\":10,\"completionTokens\":4,\"totalTokens\":14,\"cachedPromptTokens\":2,\"cacheCreationTokens\":1,\"cacheHitRate\":0.2,\"modelCalls\":3,\"contextMessages\":2,\"sessionEntries\":5,\"usageRecords\":1,\"count\":2,\"extra\":{\"nested\":true}}}'\n      ;;\n    *get_cost*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_cost\",\"success\":true,\"data\":{\"own\":{\"modelCalls\":1,\"cost\":0.1,\"costSubtotal\":0.1,\"cacheHitRate\":0.2},\"inclusive\":{\"modelCalls\":2,\"cost\":0.3,\"costSubtotal\":0.3,\"cacheHitRate\":0.25},\"models\":[{\"model\":{\"provider\":\"local\",\"modelId\":\"model\",\"profile\":null,\"thinking\":\"off\"},\"modelCalls\":2,\"cost\":0.3,\"costSubtotal\":0.3,\"cacheHitRate\":0.25}]}}'\n      ;;\n    *get_messages*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_messages\",\"success\":true,\"data\":{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"},{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Hi\"},{\"type\":\"toolCall\",\"id\":\"call-1\",\"name\":\"shell\",\"arguments\":{\"command\":\"true\"}},{\"type\":\"toolResult\",\"toolCallId\":\"call-1\",\"content\":\"done\"},{\"type\":\"unknown\",\"value\":1}]}]}}'\n      ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "/state\n/cost\n/messages\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "session: demo");
          assert (contains output "file: /tmp/demo.jsonl");
          assert (contains output "system prompt source: replacement=/tmp/system.md");
          assert (contains output "system prompt details:");
          assert (contains output "model: local/model profile=routine thinking=medium");
          assert (contains output "profile: routine");
          assert (contains output "thinking: medium");
          assert (contains output "last model: local/model profile=routine thinking=high");
          assert (contains output "prompt active: false");
          assert (contains output "token streaming: enabled");
          assert (contains output "prompt tokens: 10");
          assert (contains output "completion tokens: 4");
          assert (contains output "total tokens: 14");
          assert (contains output "cached prompt tokens: 2");
          assert (contains output "cache creation tokens: 1");
          assert (contains output "cache hit rate: 20.0%");
          assert (contains output "model calls: 3");
          assert (contains output "context messages: 2");
          assert (contains output "session entries: 5");
          assert (contains output "usage records: 1");
          assert (contains output "count: 2");
          assert (contains output "extra: {\"nested\":true}");
          assert (contains output "own:");
          assert (contains output "inclusive:");
          assert (contains output "local/model");
          assert (contains output "cost (USD): $0.300000");
          assert (contains output "[1] user\nhello\n");
          assert (contains output "[2] assistant\nHi\n");
          assert (contains output "\"type\":\"toolCall\"");
          assert (contains output "\"type\":\"toolResult\"");
          assert (contains output "\"type\":\"unknown\"");
          assert (not (contains output "\"sessionId\""))))

let test_terminal_malformed_data_pretty_fallback () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":[\"bad\"]}' ;;\n    *get_messages*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_messages\",\"success\":true,\"data\":{\"messages\":\"bad\"}}' ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "/state\n/messages\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "[ \"bad\" ]");
          assert (contains output "{ \"messages\": \"bad\" }");
          assert (not (contains output "[\"bad\"]"));
          assert (not (contains output "\"messages\":\"bad\""))))

let test_terminal_streamed_prompt_spacing () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Hel\"}]}}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"lo\"}]}}'\n      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Hello\"}]}}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "hello\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (output = "Hello\n\n");
          assert (occurrences output "Hello" = 1)))

let test_terminal_tool_result_spacing () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"working\"}]}}'\n      printf '%s\\n' '{\"type\":\"tool_result\",\"toolName\":\"shell\"}'\n      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"done\"}]}}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "hello\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (output = "working\ntool_result: shell\ndone\n\n")))

let test_terminal_tool_result_notices () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"working\"}]}}'\n      printf '%s\\n' '{\"type\":\"tool_result\",\"toolName\":\"shell\",\"summary\":\"shell command=\\\"printf hello\\\" (ok)\"}'\n      printf '%s\\n' '{\"type\":\"tool_result\",\"toolName\":\"web_search\",\"summary\":\"web_search query=\\\"bad\\nline\\\" (ok)\"}'\n      printf '%s\\n' '{\"type\":\"tool_result\",\"toolName\":\"legacy\"}'\n      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"done\"}]}}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "hello\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert
            (output
             = "working\ntool_result: shell command=\"printf hello\" (ok)\ntool_result: web_search query=\"bad\\nline\" (ok)\ntool_result: legacy\ndone\n\n")))

let run_terminal_color_script ?(extra_env=[]) color input script =
  (* Pass fixture variables only to the child process; the test environment is
     never mutated, so colour settings cannot leak into another test. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server = write_fake_server directory script in
      let env =
        environment_with
          ([ ("BOILERPLATE_COLOR", Some color);
             ("BOILERPLATE_BIN", Some server);
             ("TERM", Some "xterm-256color");
             ("NO_COLOR", None) ]
           @ extra_env)
      in
      run_main_with_input ~env input
        ["--session-dir"; directory; "terminal"; "--id"; "terminal";
         "--provider-model"; "local/model-name";
         "--models-path"; config])

let run_terminal_color_fixture ?extra_env color =
  run_terminal_color_script ?extra_env color "hello\n/quit\n"
    "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"working\"}]}}'\n      printf '%s\\n' '{\"type\":\"tool_result\",\"toolName\":\"shell\",\"summary\":\"shell command=\\\"printf hello\\\" (ok)\"}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"done\"}]}}'\n      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"done\"}]}}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"

let test_terminal_color_always () =
  let status, output, errors = run_terminal_color_fixture "always" in
  assert_clean_exit status;
  assert (errors = "");
  assert
    (output
     = "working\n"
       ^ "\027[36mtool_result:\027[0m shell command=\"printf hello\" \027[32m(ok)\027[0m\n"
       ^ "done\n\n");
  assert (occurrences output "working" = 1);
  assert (occurrences output "done" = 1);
  assert (not (contains output "you> "));
  assert (not (contains output "agent> "))

let test_terminal_special_events_respect_agent_prefix () =
  let script =
    "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"thinking_update\",\"text\":\"reason\"}'\n      printf '%s\\n' '{\"type\":\"context_compacted\",\"entryId\":\"compact-id\",\"keepUserTurns\":1,\"beforeMessages\":2,\"afterMessages\":1}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"answer\"}]}}'\n      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"answer\"}]}}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"
  in
  let status, output, errors =
    run_terminal_color_script
      ~extra_env:
        [ ("BOILERPLATE_SHOW_THINKING", Some "true");
          ("BOILERPLATE_AGENT_PREFIX", Some "") ]
      "always" "hello\n/quit\n" script
  in
  assert_clean_exit status;
  assert (errors = "");
  assert (contains output "thinking> reason");
  assert (contains output "context_compacted: compact-id");
  assert (contains output "answer");
  assert (not (contains output "\027[1;36m"));
  assert (not (contains output "agent> "));
  let status, output, errors =
    run_terminal_color_script
      ~extra_env:
        [ ("BOILERPLATE_SHOW_THINKING", Some "true");
          ("BOILERPLATE_AGENT_PREFIX", Some "agent> ") ]
      "always" "hello\n/quit\n" script
  in
  assert_clean_exit status;
  assert (errors = "");
  assert (contains output "\027[1;36magent> \027[0manswer")

let test_terminal_color_custom_agent_prefix () =
  let status, output, errors =
    run_terminal_color_fixture ~extra_env:[("BOILERPLATE_AGENT_PREFIX", Some "agent> ")]
      "always"
  in
  assert_clean_exit status;
  assert (errors = "");
  assert
    (output
     = "\027[1;36magent> \027[0mworking\n"
       ^ "\027[36mtool_result:\027[0m shell command=\"printf hello\" \027[32m(ok)\027[0m\n"
       ^ "\027[1;36magent> \027[0mdone\n\n")

let test_terminal_color_tool_exit () =
  let status, output, errors =
    run_terminal_color_script "always" "hello\n/quit\n"
      "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"tool_result\",\"toolName\":\"shell\",\"summary\":\"shell command=\\\"false\\\" (exit 7)\"}'\n      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"done\"}]}}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"
  in
  assert_clean_exit status;
  assert (errors = "");
  assert
    (output
     = "\027[36mtool_result:\027[0m shell command=\"false\" \027[31m(exit 7)\027[0m\n"
       ^ "done\n\n")

let test_terminal_color_state_and_messages () =
  let status, output, errors =
    run_terminal_color_script "always" "/state\n/messages\n/quit\n"
      "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionId\":\"demo\",\"cacheHitRate\":0.176,\"tokenStreaming\":true,\"isStreaming\":false}}'\n      ;;\n    *get_messages*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_messages\",\"success\":true,\"data\":{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"},{\"role\":\"assistant\",\"content\":\"Hi\"}]}}'\n      ;;\n  esac\ndone\n"
  in
  assert_clean_exit status;
  assert (errors = "");
  assert
    (output
     = "\027[2msession\027[0m: demo\n"
       ^ "\027[2mcache hit rate\027[0m: 17.6%\n"
       ^ "\027[2mtoken streaming\027[0m: enabled\n"
       ^ "\027[2mprompt active\027[0m: false\n"
       ^ "\027[1;36m[1] user\027[0m\nhello\n"
       ^ "\027[1;36m[2] assistant\027[0m\nHi\n")

let test_terminal_theme_commands () =
  let status, output, errors =
    run_terminal_color_script "always"
      "/theme\n/theme light\n/theme\n/theme dark\n/theme\n/theme sepia\n/theme light extra\n/quit\n"
      "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n  esac\ndone\n"
  in
  assert_clean_exit status;
  assert
    (output
     = "theme: dark\ntheme: light\ntheme: light\ntheme: dark\ntheme: dark\n");
  assert
    (errors
     = "\027[31minvalid arguments for /theme\027[0m\n"
       ^ "\027[31minvalid arguments for /theme\027[0m\n")

let test_terminal_light_state_and_message_ansi () =
  let status, output, errors =
    run_terminal_color_script "always" "/theme light\n/state\n/messages\n/quit\n"
      "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionId\":\"demo\",\"cacheHitRate\":0.176,\"tokenStreaming\":true,\"isStreaming\":false}}'\n      ;;\n    *get_messages*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_messages\",\"success\":true,\"data\":{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"},{\"role\":\"assistant\",\"content\":\"Hi\"}]}}'\n      ;;\n  esac\ndone\n"
  in
  assert_clean_exit status;
  assert (errors = "");
  assert
    (output
     = "theme: light\n"
       ^ "\027[1msession\027[0m: demo\n"
       ^ "\027[1mcache hit rate\027[0m: 17.6%\n"
       ^ "\027[1mtoken streaming\027[0m: enabled\n"
       ^ "\027[1mprompt active\027[0m: false\n"
       ^ "\027[1;34m[1] user\027[0m\nhello\n"
       ^ "\027[1;34m[2] assistant\027[0m\nHi\n");
  assert (not (contains output "\027[2"));
  assert (not (contains output "\027[1;36"));
  assert (not (contains output "\027[36"));
  assert (not (contains output "\027[33"))

let test_terminal_light_event_ansi () =
  let script =
    "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"thinking_update\",\"text\":\"reason\"}'\n      printf '%s\\n' '{\"type\":\"tool_result\",\"toolName\":\"shell\",\"summary\":\"shell command=\\\"printf hello\\\" (ok)\"}'\n      printf '%s\\n' '{\"type\":\"context_compacted\",\"entryId\":\"compact-id\",\"keepUserTurns\":1,\"beforeMessages\":2,\"afterMessages\":1}'\n      printf '%s\\n' '{\"type\":\"message_update\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"answer\"}]}}'\n      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"answer\"}]}}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"
  in
  let status, output, errors =
    run_terminal_color_script
      ~extra_env:
        [ ("BOILERPLATE_SHOW_THINKING", Some "true");
          ("BOILERPLATE_AGENT_PREFIX", Some "agent> ") ]
      "always" "/theme light\nhello\n/quit\n" script
  in
  assert_clean_exit status;
  assert (errors = "");
  assert (contains output "\027[35mthinking> reason\027[0m\n");
  assert (contains output "\027[34mtool_result:\027[0m");
  assert (contains output "\027[32m(ok)\027[0m");
  assert (contains output "\027[34mcontext_compacted: compact-id");
  assert (contains output "\027[1;34magent> \027[0manswer");
  assert (not (contains output "\027[2"));
  assert (not (contains output "\027[1;36"));
  assert (not (contains output "\027[36"));
  assert (not (contains output "\027[33"))

let test_terminal_color_state_null () =
  let status, output, errors =
    run_terminal_color_script "always" "/state\n/quit\n"
      "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"cacheHitRate\":null}}'\n      ;;\n  esac\ndone\n"
  in
  assert_clean_exit status;
  assert (errors = "");
  assert (output = "\027[2mcache hit rate\027[0m: n/a\n")

let test_terminal_color_error () =
  let status, output, errors =
    run_terminal_color_script "always" "/state\n/quit\n"
      "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":false,\"error\":\"boom\"}'\n      ;;\n  esac\ndone\n"
  in
  assert_clean_exit status;
  assert (output = "");
  assert (errors = "\027[31mboom\027[0m\n")

let test_terminal_color_never () =
  let status, output, errors = run_terminal_color_fixture "never" in
  assert_clean_exit status;
  assert (errors = "");
  assert (not (contains output "\027"));
  assert (not (contains output "agent> "));
  assert (output
          = "working\ntool_result: shell command=\"printf hello\" (ok)\ndone\n\n")

let test_terminal_multiline_input () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let request_log = Filename.concat directory "multiline-requests.jsonl" in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}' ;;\n  esac\n  case \"$line\" in\n    *prompt*) printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}' ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          Unix.putenv "RPC_REQUEST_LOG" request_log;
          let status, output, errors =
            run_main_with_input
              "first\\\nsecond\n\nthird\\\n\n/help\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (contains output "Multi-line");
          let requests = read_file request_log in
          let messages =
            String.split_on_char '\n' requests
            |> List.filter_map (fun line ->
                   if line = "" then None
                   else
                     let request = Yojson.Basic.from_string line in
                     match json_field "type" request with
                     | Some (`String "prompt") -> json_field "message" request
                     | _ -> None)
          in
          assert
            (messages =
               [`String "first\nsecond"; `String "third\n"])))

let test_terminal_multiline_eof () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let request_log = Filename.concat directory "multiline-eof-requests.jsonl" in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          Unix.putenv "RPC_REQUEST_LOG" request_log;
          let status, _output, errors =
            run_main_with_input "unfinished\\\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert (match status with Unix.WEXITED 0 -> false | _ -> true);
          assert (contains errors "unterminated multi-line input");
          assert (not (Sys.file_exists request_log)
                  || read_file request_log = "{\"type\":\"get_state\"}\n")))

let test_terminal_empty_prompt_has_no_extra_spacing () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n    *prompt*)\n      printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true}'\n      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}'\n      ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "hello\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (errors = "");
          assert (output = "")))

let test_terminal_early_error_and_eof () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *prompt*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":false,\"error\":\"early boom\"}' ;;\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"ok\":true}}' ;;\n  esac\ndone\n"
      in
      with_fake_server server (fun () ->
          let status, output, errors =
            run_main_with_input "hello\n/state\n/quit\n"
              ["--session-dir"; directory; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (contains output "ok: true");
          assert (contains errors "early boom"));
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let server =
        write_fake_server directory
          "#!/bin/sh\nIFS= read -r line\nprintf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}'\nIFS= read -r line\nexit 0\n"
      in
      with_fake_server server (fun () ->
          let status, _output, errors =
            run_main_with_input "hello\n"
              ["--session-dir"; directory; "terminal";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert (match status with Unix.WEXITED code -> code <> 0 | _ -> true);
          assert (contains errors "RPC server closed the connection"))))

let test_rpc_profile_state_metadata () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "profile-models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"model-name\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"high\"}}]}}}";
      let prompt = Filename.concat directory "rpc-profile-system.md" in
      write prompt "rpc profile system marker";
      let root = Filename.concat directory "rpc-profile-skills" in
      Unix.mkdir root 0o755;
      let demo = Filename.concat root "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      let request_log = Filename.concat directory "rpc-profile-request.json" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"profile reply\"}}]}' > \"$out\"\n";
      Unix.putenv "CURL_REQUEST_LOG" request_log;
      Unix.chmod curl 0o755;
      let _ = ok (Store.create ~session_dir:directory ~id:"profile-state" ~cwd:"/tmp/work") in
      let profiles =
        "{\"routine\":{\"provider\":\"local\",\"model\":\"model-name\",\"thinking\":\"medium\"}}"
      in
      let env =
        environment_with
          [ "BOILERPLATE_CONFIG", Some "";
            "BOILERPLATE_MODEL", None; "BOILERPLATE_PROFILE", None;
            "BOILERPLATE_PROFILES", Some profiles; "CURL", Some curl;
            "BOILERPLATE_SYSTEM_PROMPT_FILE", Some prompt;
            "BOILERPLATE_SKILLS", Some root ]
      in
      let output, errors, status =
        run_rpc_commands_with_profile_env ~env ~profile:"routine" ~id:"profile-state"
          ~directory ~config
          ~commands:
            [ "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"hello\"}";
              "{\"id\":\"2\",\"type\":\"get_state\"}" ]
      in
      assert_clean_exit status;
      assert (errors = "");
      assert (contains output "profile reply");
      assert (contains output "\"profile\":\"routine\"");
      assert (contains output "\"thinking\":\"medium\"");
      assert (contains output "\"lastModel\":");
      assert (contains output "\"modelId\":\"model-name\"");
      assert (contains output "\"provider\":\"local\"");
      let request = read_file request_log in
      assert (contains request "rpc profile system marker");
      assert (contains request "- demo: Demo skill");
      assert (occurrences request "\"role\":\"system\"" = 1);
      let session = read_file (Store.session_path directory "profile-state") in
      assert (contains session "\"type\":\"usage\"");
      assert (contains session "\"profile\":\"routine\"");
      assert (contains session "\"thinking\":\"medium\""))

let test_main_cli_profile_prompt_skill_and_usage () =
  with_temp_dir (fun directory ->
      let payload = "\xF3\xA0\x81\x8F" in
      let config = Filename.concat directory "cli-profile-models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"model-name\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"high\"}}]}}}";
      let prompt = Filename.concat directory "cli-system.md" in
      write prompt "cli system marker";
      let root = Filename.concat directory "cli-skills" in
      Unix.mkdir root 0o755;
      let demo = Filename.concat root "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      let request_log = Filename.concat directory "cli-request.json" in
      let curl = Filename.concat directory "cli-fake-curl" in
      write curl
        "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"cli reply\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_REQUEST_LOG" request_log;
      Unix.putenv "BOILERPLATE_CONFIG" "";
      Unix.putenv "BOILERPLATE_MODEL" "";
      Unix.putenv "BOILERPLATE_PROFILE" "";
      Unix.putenv "BOILERPLATE_PROFILES"
        "{\"routine\":{\"provider\":\"local\",\"model\":\"model-name\",\"thinking\":\"medium\"}}";
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" prompt;
      Unix.putenv "BOILERPLATE_SKILLS" root;
      let _ = ok (Store.create ~session_dir:directory ~id:"cli-demo" ~cwd:"/tmp/work") in
      let status, output, errors =
        run_main
          [ "--session-dir"; directory; "run"; "--profile"; "routine";
            "--models-path"; config; "cli-demo"; "hello" ^ payload ]
      in
      assert_clean_exit status;
      assert (contains output "cli reply");
      let request = read_file request_log in
      assert (contains request "hello");
      assert (not (contains request payload));
      assert (errors = "[hidden-unicode: stripped tag-block count=1 offsets=5 codepoints=U+E004F]\n");
      assert (contains request "cli system marker");
      assert (contains request "- demo: Demo skill");
      assert (occurrences request "\"role\":\"system\"" = 1);
      let session = read_file (Store.session_path directory "cli-demo") in
      assert (contains session "\"type\":\"usage\"");
      assert (contains session "\"profile\":\"routine\"");
      assert (contains session "\"thinking\":\"medium\""))

let test_rpc_sigint_cancels_and_continues () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "rpc-sigint-cancel" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let count = Filename.concat directory "curl-count" in
      let curl_pid = Filename.concat directory "curl.pid" in
      let curl_child_pid = Filename.concat directory "curl-child.pid" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        ("#!/bin/sh\ncount=0\n"
         ^ "if [ -f \"$CURL_COUNT\" ]; then count=$(cat \"$CURL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_COUNT\"\n"
         ^ "out=\nwhile [ $# -gt 0 ]; do\n"
         ^ "  case \"$1\" in --output) out=$2; shift 2 ;; *) shift ;; esac\n"
         ^ "done\n"
         ^ "if [ \"$count\" -eq 1 ]; then\n"
         ^ "  echo $$ > \"$CURL_PID\"\n"
         ^ "  printf '%s\\n\\n' 'data: {\"choices\":[{\"delta\":{\"reasoning_content\":\"cancel reasoning\"}}]}' > \"$out\"\n"
         ^ "  sleep 30 &\n"
         ^ "  echo $! > \"$CURL_CHILD_PID\"\n"
         ^ "  wait\n"
         ^ "else\n"
         ^ "  printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok reply\"}}]}' > \"$out\"\n"
         ^ "fi\n");
      Unix.chmod curl 0o755;
      let env =
        environment_with
          [ ("CURL", Some curl); ("CURL_COUNT", Some count);
            ("CURL_PID", Some curl_pid); ("CURL_CHILD_PID", Some curl_child_pid) ]
      in
      let exe = main_exe () in
      let arguments =
        [| exe; "rpc"; "--session-dir"; directory; "--id"; id;
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments env
      in
      let server_pid = Unix.process_full_pid (server_out, server_in, server_err) in
      let finished = ref false in
      Fun.protect
        ~finally:(fun () ->
          if not !finished then (
            (try Unix.kill server_pid Sys.sigkill with _ -> ());
            (try close_out server_in with _ -> ());
            (try close_in server_out with _ -> ());
            (try close_in server_err with _ -> ());
            (try ignore (Unix.waitpid [] server_pid) with _ -> ())))
        (fun () ->
          let transcript = ref [] in
          let read_event () =
            let line =
              read_line_deadline (Unix.descr_of_in_channel server_out)
                (Unix.gettimeofday () +. 10.)
            in
            transcript := line :: !transcript;
            ignore (Yojson.Basic.from_string line);
            line
          in
          let rec until fragment =
            let line = read_event () in
            if not (contains line fragment) then until fragment
          in
          output_string server_in
            "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"cancel me\"}\n";
          flush server_in;
          until "\"type\":\"message_start\"";
          wait_for_file curl_pid;
          wait_for_file curl_child_pid;
          until "\"type\":\"thinking_update\"";
          Unix.kill server_pid Sys.sigint;
          until "\"type\":\"agent_settled\"";
          let first = String.concat "\n" (List.rev !transcript) in
          assert (occurrences first "\"type\":\"agent_settled\"" = 1);
          assert
            (contains first
               "\"type\":\"agent_settled\",\"aborted\":true,\"error\":\"generation cancelled\"");
          assert (not (contains first "\"type\":\"message_end\""));
          assert (contains first "cancel reasoning");
          assert (not (rpc_process_is_live (read_pid_file curl_pid)));
          assert (not (rpc_process_is_live (read_pid_file curl_child_pid)));
          assert_run_lock_released ~session_dir:directory ~id;
          ignore (Unix.select [] [] [] 0.1);
          Unix.kill server_pid Sys.sigint;
          output_string server_in "{\"id\":\"2\",\"type\":\"get_state\"}\n";
          flush server_in;
          until "\"command\":\"get_state\"";
          output_string server_in
            "{\"id\":\"3\",\"type\":\"prompt\",\"message\":\"normal again\"}\n";
          flush server_in;
          until "\"type\":\"agent_settled\"";
          let all = String.concat "\n" (List.rev !transcript) in
          assert (occurrences all "\"type\":\"agent_settled\"" = 2);
          assert (contains all "\"aborted\":false");
          assert (contains all "ok reply");
          close_out server_in;
          ignore (read_all_exact server_out);
          let errors = read_all_exact server_err in
          let status = Unix.close_process_full (server_out, server_in, server_err) in
          finished := true;
          assert_clean_exit status;
          assert (errors = "");
          let session = ok (Store.read ~session_dir:directory ~id) in
          let messages = ok (Context.messages session) in
          assert
            (List.map (fun message -> message.Context.role) messages
             = ["user"; "assistant"])))

let test_rpc_sigint_cancels_tool_tree () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "rpc-sigint-tool" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let count = Filename.concat directory "tool-curl-count" in
      let curl = write_sequence_curl directory [shell_true_response "call-1"; ok_reply] in
      let tool_pid = Filename.concat directory "tool.pid" in
      let tool_child_pid = Filename.concat directory "tool-child.pid" in
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox
        ("#!/bin/sh\necho $$ > \"$TOOL_PID\"\n"
         ^ "sleep 30 &\necho $! > \"$TOOL_CHILD_PID\"\nwait\n");
      Unix.chmod sandbox 0o755;
      let env =
        environment_with
          [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some count);
            ("BOILERPLATE_SANDBOX", Some sandbox);
            ("TOOL_PID", Some tool_pid); ("TOOL_CHILD_PID", Some tool_child_pid) ]
      in
      let exe = main_exe () in
      let arguments =
        [| exe; "rpc"; "--session-dir"; directory; "--id"; id;
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments env
      in
      let server_pid = Unix.process_full_pid (server_out, server_in, server_err) in
      let finished = ref false in
      Fun.protect
        ~finally:(fun () ->
          if not !finished then (
            (try Unix.kill server_pid Sys.sigkill with _ -> ());
            (try close_out server_in with _ -> ());
            (try close_in server_out with _ -> ());
            (try close_in server_err with _ -> ());
            (try ignore (Unix.waitpid [] server_pid) with _ -> ())))
        (fun () ->
          let transcript = ref [] in
          let read_event () =
            let line =
              read_line_deadline (Unix.descr_of_in_channel server_out)
                (Unix.gettimeofday () +. 10.)
            in
            transcript := line :: !transcript;
            ignore (Yojson.Basic.from_string line);
            line
          in
          let rec until fragment =
            let line = read_event () in
            if not (contains line fragment) then until fragment
          in
          output_string server_in
            "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"run tool\"}\n";
          flush server_in;
          wait_for_file tool_pid;
          wait_for_file tool_child_pid;
          Unix.kill server_pid Sys.sigint;
          until "\"type\":\"agent_settled\"";
          let first = String.concat "\n" (List.rev !transcript) in
          assert (occurrences first "\"type\":\"agent_settled\"" = 1);
          assert
            (contains first
               "\"type\":\"agent_settled\",\"aborted\":true,\"error\":\"generation cancelled\"");
          assert (not (contains first "\"type\":\"tool_result\""));
          assert (not (rpc_process_is_live (read_pid_file tool_pid)));
          assert (not (rpc_process_is_live (read_pid_file tool_child_pid)));
          assert_run_lock_released ~session_dir:directory ~id;
          output_string server_in
            "{\"id\":\"2\",\"type\":\"prompt\",\"message\":\"normal again\"}\n";
          flush server_in;
          until "\"type\":\"agent_settled\"";
          let all = String.concat "\n" (List.rev !transcript) in
          assert (occurrences all "\"type\":\"agent_settled\"" = 2);
          assert (contains all "\"aborted\":false");
          assert (contains all "ok reply");
          close_out server_in;
          ignore (read_all_exact server_out);
          let errors = read_all_exact server_err in
          let status = Unix.close_process_full (server_out, server_in, server_err) in
          finished := true;
          assert_clean_exit status;
          assert (errors = "");
          let raw = read_file (Store.session_path directory id) in
          assert (contains raw "\"type\":\"toolCall\"");
          assert (contains raw "\"type\":\"usage\"");
          assert (not (contains raw "\"role\":\"toolResult\""));
          ignore (ok (Store.read ~session_dir:directory ~id))))

let test_rpc_sigint_cancels_subagent_tree () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "rpc-sigint-subagent" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let count = Filename.concat directory "subagent-curl-count" in
      let curl_pid = Filename.concat directory "subagent-curl.pid" in
      let curl_child_pid = Filename.concat directory "subagent-curl-child.pid" in
      let child_pid = Filename.concat directory "subagent-child.pid" in
      let curl = Filename.concat directory "subagent-fake-curl" in
      write curl
        ("#!/bin/sh\ncount=0\n"
         ^ "if [ -f \"$CURL_COUNT\" ]; then count=$(cat \"$CURL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_COUNT\"\n"
         ^ "out=\nwhile [ $# -gt 0 ]; do\n"
         ^ "  case \"$1\" in --output) out=$2; shift 2 ;; *) shift ;; esac\n"
         ^ "done\n"
         ^ "if [ \"$count\" -eq 1 ]; then\n"
         ^ "  printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"sub-1\",\"function\":{\"name\":\"subagent\",\"arguments\":{\"tasks\":[\"child task\"]}}}]}}]}' > \"$out\"\n"
         ^ "elif [ \"$count\" -eq 2 ]; then\n"
         ^ "  echo $$ > \"$CURL_PID\"\n"
         ^ "  echo $PPID > \"$SUBAGENT_PID\"\n"
         ^ "  sleep 30 &\n"
         ^ "  echo $! > \"$CURL_CHILD_PID\"\n"
         ^ "  wait\n"
         ^ "else\n"
         ^ "  printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"subagent recovery\"}}]}' > \"$out\"\n"
         ^ "fi\n");
      Unix.chmod curl 0o755;
      let env =
        environment_with
          [ ("CURL", Some curl); ("CURL_COUNT", Some count);
            ("CURL_PID", Some curl_pid); ("CURL_CHILD_PID", Some curl_child_pid);
            ("SUBAGENT_PID", Some child_pid);
            ("BOILERPLATE_SUBAGENT_TIMEOUT", Some "10") ]
      in
      let exe = main_exe () in
      let arguments =
        [| exe; "rpc"; "--session-dir"; directory; "--id"; id;
           "--provider-model"; "local/model-name";
           "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments env
      in
      let server_pid = Unix.process_full_pid (server_out, server_in, server_err) in
      let finished = ref false in
      Fun.protect
        ~finally:(fun () ->
          if not !finished then (
            (try Unix.kill server_pid Sys.sigkill with _ -> ());
            (try close_out server_in with _ -> ());
            (try close_in server_out with _ -> ());
            (try close_in server_err with _ -> ());
            (try ignore (Unix.waitpid [] server_pid) with _ -> ())))
        (fun () ->
          let transcript = ref [] in
          let read_event () =
            let line =
              read_line_deadline (Unix.descr_of_in_channel server_out)
                (Unix.gettimeofday () +. 10.)
            in
            transcript := line :: !transcript;
            ignore (Yojson.Basic.from_string line);
            line
          in
          let rec until fragment =
            let line = read_event () in
            if not (contains line fragment) then until fragment
          in
          output_string server_in
            "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"delegate\"}\n";
          flush server_in;
          wait_for_file curl_pid;
          wait_for_file curl_child_pid;
          wait_for_file child_pid;
          Unix.kill server_pid Sys.sigint;
          until "\"type\":\"agent_settled\"";
          let first = String.concat "\n" (List.rev !transcript) in
          assert (occurrences first "\"type\":\"agent_settled\"" = 1);
          assert
            (contains first
               "\"type\":\"agent_settled\",\"aborted\":true,\"error\":\"generation cancelled\"");
          assert (not (rpc_process_is_live (read_pid_file curl_pid)));
          assert (not (rpc_process_is_live (read_pid_file curl_child_pid)));
          assert (not (rpc_process_is_live (read_pid_file child_pid)));
          output_string server_in
            "{\"id\":\"2\",\"type\":\"prompt\",\"message\":\"normal again\"}\n";
          flush server_in;
          until "\"type\":\"agent_settled\"";
          let all = String.concat "\n" (List.rev !transcript) in
          assert (occurrences all "\"type\":\"agent_settled\"" = 2);
          assert (contains all "\"aborted\":false");
          assert (contains all "subagent recovery");
          close_out server_in;
          ignore (read_all_exact server_out);
          let errors = read_all_exact server_err in
          let status = Unix.close_process_full (server_out, server_in, server_err) in
          finished := true;
          assert_clean_exit status;
          assert (errors = "");
          ignore (ok (Store.read ~session_dir:directory ~id))))

let test_terminal_sigint_cancels_and_continues () =
  (* The terminal consumes settlement events; their exact count is asserted by
     the RPC integration tests above. *)
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "terminal-sigint-cancel" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let count = Filename.concat directory "terminal-curl-count" in
      let curl_pid = Filename.concat directory "terminal-curl.pid" in
      let curl_child_pid = Filename.concat directory "terminal-curl-child.pid" in
      let curl = Filename.concat directory "terminal-fake-curl" in
      write curl
        ("#!/bin/sh\ncount=0\n"
         ^ "if [ -f \"$CURL_COUNT\" ]; then count=$(cat \"$CURL_COUNT\"); fi\n"
         ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_COUNT\"\n"
         ^ "out=\nwhile [ $# -gt 0 ]; do\n"
         ^ "  case \"$1\" in --output) out=$2; shift 2 ;; *) shift ;; esac\n"
         ^ "done\n"
         ^ "if [ \"$count\" -eq 1 ]; then\n"
         ^ "  echo $$ > \"$CURL_PID\"\n"
         ^ "  sleep 30 &\n"
         ^ "  echo $! > \"$CURL_CHILD_PID\"\n"
         ^ "  wait\n"
         ^ "else\n"
         ^ "  printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"terminal ok\"}}]}' > \"$out\"\n"
         ^ "fi\n");
      Unix.chmod curl 0o755;
      let exe = main_exe () in
      let env =
        environment_with
          [ ("BOILERPLATE_BIN", Some exe); ("CURL", Some curl);
            ("CURL_COUNT", Some count); ("CURL_PID", Some curl_pid);
            ("CURL_CHILD_PID", Some curl_child_pid) ]
      in
      let input_read, input_write = Unix.pipe () in
      let output_read, output_write = Unix.pipe () in
      let error_read, error_write = Unix.pipe () in
      let pid =
        match Unix.fork () with
        | 0 ->
          Unix.close input_write;
          Unix.close output_read;
          Unix.close error_read;
          (try ignore (Unix.setsid ()) with Unix.Unix_error _ -> ());
          Unix.dup2 input_read Unix.stdin;
          Unix.dup2 output_write Unix.stdout;
          Unix.dup2 error_write Unix.stderr;
          Unix.close input_read;
          Unix.close output_write;
          Unix.close error_write;
          let arguments =
            [| exe; "--session-dir"; directory; "terminal"; "--id"; id;
               "--provider-model"; "local/model-name";
               "--models-path"; config |]
          in
          Unix.execve exe arguments env
        | pid -> pid
      in
      Unix.close input_read;
      Unix.close output_write;
      Unix.close error_write;
      let terminal_in = Unix.out_channel_of_descr input_write in
      let terminal_out = Unix.in_channel_of_descr output_read in
      let terminal_err = Unix.in_channel_of_descr error_read in
      let finished = ref false in
      Fun.protect
        ~finally:(fun () ->
          if not !finished then (
            (try Unix.kill (-pid) Sys.sigkill with _ -> ());
            (try close_out terminal_in with _ -> ());
            (try close_in terminal_out with _ -> ());
            (try close_in terminal_err with _ -> ());
            (try ignore (Unix.waitpid [] pid) with _ -> ())))
        (fun () ->
          output_string terminal_in "cancel terminal generation\n";
          flush terminal_in;
          wait_for_file curl_pid;
          wait_for_file curl_child_pid;
          Unix.kill (-pid) Sys.sigint;
          let error =
            read_line_deadline (Unix.descr_of_in_channel terminal_err)
              (Unix.gettimeofday () +. 10.)
          in
          assert (contains error "generation cancelled");
          assert (rpc_process_is_live pid);
          assert (not (rpc_process_is_live (read_pid_file curl_pid)));
          assert (not (rpc_process_is_live (read_pid_file curl_child_pid)));
          output_string terminal_in "normal terminal generation\n";
          flush terminal_in;
          let rec wait_for_reply () =
            let line =
              read_line_deadline (Unix.descr_of_in_channel terminal_out)
                (Unix.gettimeofday () +. 10.)
            in
            if not (contains line "terminal ok") then wait_for_reply ()
          in
          wait_for_reply ();
          output_string terminal_in "/quit\n";
          flush terminal_in;
          close_out terminal_in;
          ignore (read_all_exact terminal_out);
          ignore (read_all_exact terminal_err);
          let _, status = Test_support.wait_for pid in
          finished := true;
          assert_clean_exit status))
let test_terminal_compact_and_context_event () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let request_log = Filename.concat directory "compact-requests.jsonl" in
      let server =
        write_fake_server directory
          ("#!/bin/sh\nwhile IFS= read -r line; do\n"
           ^ "  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n"
           ^ "  case \"$line\" in\n"
           ^ "    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n"
           ^ "    *compact*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"compact\",\"success\":true,\"data\":{\"entryId\":\"compact-id\"}}' ;;\n"
           ^ "    *prompt*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"prompt\",\"success\":true,\"data\":{\"disposition\":\"started\"}}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"context_compacted\",\"entryId\":\"compact-event\",\"keepUserTurns\":1,\"beforeMessages\":8,\"afterMessages\":3}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"done\"}]}}'\n"
           ^ "      printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":false}' ;;\n"
           ^ "  esac\ndone\n")
      in
      with_fake_server server (fun () ->
          Unix.putenv "RPC_REQUEST_LOG" request_log;
          let status, output, errors =
            run_main_with_input
              "/compact 2\n/compact nope\n/compact -1\n/compact 1 2\nhello\n/quit\n"
              ["--session-dir"; directory; "terminal"; "--id"; "terminal-compact";
               "--provider-model"; "local/model-name";
               "--models-path"; config]
          in
          assert_clean_exit status;
          assert (contains errors "non-negative integer");
          assert (contains errors "invalid arguments for /compact");
          assert (contains output "compact-id");
          assert
            (contains output
               "context_compacted: compact-event keepUserTurns=1 messages=8->3");
          let requests = read_file request_log in
          assert (occurrences requests "\"type\":\"compact\"" = 1);
          assert (contains requests "\"keepUserTurns\":2")))



let test_rpc_serve_recovers_inherited_nonblocking_stdin () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "rpc-inherited-nonblocking-stdin" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let input_read, input_write = Unix.pipe () in
      let output_read, output_write = Unix.pipe () in
      let error_read, error_write = Unix.pipe () in
      match Unix.fork () with
      | 0 ->
        (try
           Unix.close input_write;
           Unix.close output_read;
           Unix.close error_read;
           Unix.dup2 input_read Unix.stdin;
           Unix.dup2 output_write Unix.stdout;
           Unix.dup2 error_write Unix.stderr;
           Unix.close input_read;
           Unix.close output_write;
           Unix.close error_write;
           Unix.set_nonblock Unix.stdin;
           (match
              Rpc.serve ~session_dir:directory ~id
                ~provider_model:"local/model-name" ~models_path:config
            with
            | Ok () -> Unix._exit 0
            | Error error ->
              let channel = Unix.out_channel_of_descr Unix.stderr in
              output_string channel (error ^ "\n");
              flush channel;
              Unix._exit 1)
         with _ -> Unix._exit 2)
      | pid ->
        Unix.close input_read;
        Unix.close output_write;
        Unix.close error_write;
        let input = Unix.out_channel_of_descr input_write in
        let output = Unix.in_channel_of_descr output_read in
        let errors = Unix.in_channel_of_descr error_read in
        let finished = ref false in
        Fun.protect
          ~finally:(fun () ->
            if not !finished then (
              (try Unix.kill pid Sys.sigkill with _ -> ());
              (try close_out input with _ -> ());
              (try close_in output with _ -> ());
              (try close_in errors with _ -> ());
              (try ignore (Unix.waitpid [] pid) with _ -> ())))
          (fun () ->
            output_string input "{\"id\":\"1\",\"type\":\"get_state\"}\n";
            flush input;
            let first =
              read_line_deadline output_read (Unix.gettimeofday () +. 10.)
            in
            assert (contains first "\"command\":\"get_state\",\"success\":true");
            close_out input;
            let remainder = read_all output in
            let error_text = read_all errors in
            let _, status = Unix.waitpid [] pid in
            finished := true;
            assert_clean_exit status;
            assert (error_text = "");
            assert (remainder = "")))

let test_rpc_tool_cannot_change_rpc_stdin_mode () =
  with_temp_dir (fun directory ->
      let config = write_models_config directory in
      let id = "rpc-tool-stdin" in
      let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
      let counter = Filename.concat directory "curl-count" in
      let curl = write_sequence_curl directory [shell_true_response "call-1"; ok_reply] in
      let release = Filename.concat directory "tool-stdin-release" in
      let marker = Filename.concat directory "tool-stdin-changed" in
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox
        ("#!/bin/sh\nworkspace=$2\nshift 2\ncd \"$workspace\"\n"
         ^ "exec 9<&0\n"
         ^ "(\n"
         ^ "  while [ ! -f \"$TOOL_STDIN_RELEASE\" ]; do sleep 0.01; done\n"
         ^ "  python3 -c 'import fcntl, os; fcntl.fcntl(0, fcntl.F_SETFL, fcntl.fcntl(0, fcntl.F_GETFL) | os.O_NONBLOCK)' <&9\n"
         ^ "  printf changed > \"$TOOL_STDIN_MARKER\"\n"
         ^ ") >/dev/null 2>&1 &\n"
         ^ "exec 9<&-\n"
         ^ "exec \"$@\"\n");
      Unix.chmod sandbox 0o755;
      let env =
        environment_with
          [ ("CURL", Some curl); ("CURL_CALL_COUNT", Some counter);
            ("BOILERPLATE_SANDBOX", Some sandbox);
            ("TOOL_STDIN_RELEASE", Some release);
            ("TOOL_STDIN_MARKER", Some marker) ]
      in
      let exe = main_exe () in
      let arguments =
        [| exe; "rpc"; "--session-dir"; directory; "--id"; id;
           "--provider-model"; "local/model-name"; "--models-path"; config |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments env
      in
      let server_pid = Unix.process_full_pid (server_out, server_in, server_err) in
      let finished = ref false in
      Fun.protect
        ~finally:(fun () ->
          if not !finished then (
            (try write release "cleanup" with _ -> ());
            (try Unix.kill server_pid Sys.sigkill with _ -> ());
            (try close_out server_in with _ -> ());
            (try close_in server_out with _ -> ());
            (try close_in server_err with _ -> ());
            (try ignore (Unix.waitpid [] server_pid) with _ -> ())))
        (fun () ->
          let transcript = Buffer.create 4096 in
          let read_event () =
            let line =
              read_line_deadline (Unix.descr_of_in_channel server_out)
                (Unix.gettimeofday () +. 10.)
            in
            Buffer.add_string transcript line;
            Buffer.add_char transcript '\n';
            line
          in
          let rec until fragment =
            let line = read_event () in
            if not (contains line fragment) then until fragment
          in
          output_string server_in
            "{\"id\":\"1\",\"type\":\"prompt\",\"message\":\"run tool\"}\n";
          flush server_in;
          until "\"type\":\"agent_settled\"";
          write release "release";
          wait_for_file marker;
          output_string server_in "{\"id\":\"2\",\"type\":\"get_state\"}\n";
          flush server_in;
          until "\"command\":\"get_state\"";
          close_out server_in;
          Buffer.add_string transcript (read_all server_out);
          let errors = read_all server_err in
          let status = Unix.close_process_full (server_out, server_in, server_err) in
          finished := true;
          assert_clean_exit status;
          assert (errors = "");
          assert
            (contains (Buffer.contents transcript)
               "\"command\":\"get_state\",\"success\":true")))

let () =
  Test_support.run_tests
    [ test_rpc_serve_recovers_inherited_nonblocking_stdin;
      test_rpc_tool_cannot_change_rpc_stdin_mode;
      test_read_all_bounds_output;
      test_tool_result_event;
      test_live_status_events;
      test_context_compacted_event;
      test_rpc_process;
      test_rpc_subagents_empty;
      test_rpc_system_prompt_reaches_request_only;
      test_rpc_prompt_snapshot_survives_file_changes;
      test_rpc_serve_with_system_prompt_injection;
      test_rpc_prompt_load_failure_is_returned;
      test_rpc_prompt_success_resets_streaming;
      test_rpc_prompt_streams_message_updates;
      test_rpc_prompt_model_load_failure_resets_streaming;
      test_rpc_prompt_model_parse_failure_resets_streaming;
      test_rpc_command_errors_continue;
      test_rpc_missing_session_prompt_creates;
      test_rpc_corrupt_session_recovers;
      test_rpc_client_check_response;
      test_rpc_client_delivers_lines_before_server_exit;
      test_rpc_client_nonzero_exit;
      test_rpc_client_spawn_failure;
      test_rpc_client_rejects_missing_option_values;
      test_rpc_prompt_run_lock_failure_rejects_before_start;
      test_rpc_prompt_run_lock_busy_rejected;
      test_rpc_default_session_id_from_cwd;
      test_rpc_invalid_session_id;
      test_rpc_get_state_metadata;
      test_rpc_get_state_context_fields;
      test_rpc_session_name_command;
      test_rpc_get_state_prompt_sources;
      test_rpc_get_state_empty_metrics;
      test_rpc_get_state_todos;
      test_rpc_get_state_usage_metrics;
      test_rpc_get_state_derives_total_tokens;
      test_rpc_get_state_cost_aggregation;
      test_rpc_get_state_subagent_usage;
      test_rpc_get_cost_breakdown;
      test_rpc_get_state_subagent_unknown_usage;
      test_rpc_prompt_multiple_tool_failures_allow_recovery;
      test_rpc_prompt_tool_failure_then_recovery;
      test_rpc_get_messages_details_serialization;
      test_rpc_get_messages_derives_legacy_tool_summary;
      test_rpc_get_messages_derives_summary_for_null_and_other_details;
      test_rpc_compact_command;
      test_rpc_automatic_compaction_event;
      test_rpc_prompt_steering_and_follow_up_clean_hidden_unicode;
      test_rpc_prompt_empty_message_and_id_handling;
      test_rpc_client_without_boilerplate_bin;
      test_rpc_prompt_tool_result_append_failure;
      test_run_tools_loop_exhaustion_exits_one;
      test_rpc_prompt_first_turn_append_failure;
      test_rpc_prompt_later_append_failure;
      test_run_tools_detailed_result_ordering;
      test_run_tools_detailed_unknown_tool_allows_recovery;
      test_run_tools_injected_capabilities;
      test_run_tools_injected_tool_error_allows_retry;
      test_rpc_prompt_model_exit_failure_resets_streaming;
      test_rpc_prompt_context_failure_resets_streaming;
      test_rpc_durable_live_event_boundary;
      test_rpc_live_event_failure_preserves_durable_history;
      test_rpc_tool_loop_partial_session;
      test_rpc_max_turns_env;
      test_rpc_max_turns_invalid;
      test_rpc_prompt_tool_loop_exhaustion_resets_streaming;
      test_default_turn_limit_ignores_ambient_setting;
      test_main_cli_argument_parsing;
      test_main_cli_retained_content;
      test_main_cli_required_model_errors;
      test_main_prompt_file_errors_reach_all_run_commands;
      test_main_cli_profile_prompt_skill_and_usage;
      test_terminal_compact_and_context_event;
      test_main_cli_session_commands;
      test_main_cli_list_creates_missing_session_dir;
      test_main_cli_session_directory_scope;
      test_run_tools_stream_prints_deltas_without_duplicate_reply;
      test_main_cli_skills_memory_defaults;
      test_main_cli_skills_memory_import;
      test_rpc_get_messages_invalid_entry;
      test_rpc_get_state_provider_model_fallback;
      test_rpc_client_unconfigured_model_error;
      test_rpc_client_missing_models_error;
      test_rpc_multi_content_details;
      test_rpc_tool_prompt;
      test_rpc_timed_tool_call_events;
      test_rpc_provider_model_slashes;
      test_main_cli_context_edit_mutations;
      test_main_cli_branch_summary_and_custom_message;
      test_rpc_nonblocking_read_preserves_descriptor_mode;
      test_rpc_persistent_connection_api;
      test_rpc_rollback_and_context_edit_commands;
      test_rpc_prompt_rejects_version_one_before_start;
      test_terminal_creates_missing_session;
      test_terminal_repl_commands_and_delta_display;
      test_terminal_todo_command;
      test_terminal_subagents_command;
      test_terminal_readable_state_and_messages;
      test_terminal_malformed_data_pretty_fallback;
      test_terminal_streamed_prompt_spacing;
      test_terminal_tool_result_spacing;
      test_terminal_tool_result_notices;
      test_terminal_color_always;
      test_terminal_color_never;
      test_terminal_color_tool_exit;
      test_terminal_color_state_and_messages;
      test_terminal_theme_commands;
      test_terminal_light_state_and_message_ansi;
      test_terminal_light_event_ansi;
      test_terminal_color_state_null;
      test_terminal_color_error;
      test_terminal_special_events_respect_agent_prefix;
      test_terminal_color_custom_agent_prefix;
      test_terminal_multiline_input;
      test_terminal_multiline_eof;
      test_terminal_empty_prompt_has_no_extra_spacing;
      test_terminal_early_error_and_eof;
      test_rpc_get_state_reports_version;
      test_rpc_get_state_git_branch;
      test_rpc_profile_state_metadata;
      test_rpc_sigint_cancels_and_continues;
      test_rpc_sigint_cancels_tool_tree;
      test_rpc_sigint_cancels_subagent_tree;
      test_terminal_sigint_cancels_and_continues ];
  print_endline "test_rpc: ok"
