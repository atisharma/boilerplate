module Subagent = Ocaml_agent.Subagent
module Tool = Ocaml_agent.Tool
module Tools = Ocaml_agent.Tools
module Store = Ocaml_agent.Store
module Model = Ocaml_agent.Model
module Subagent_depth = Ocaml_agent.Subagent_depth
module Agent_loop = Ocaml_agent.Agent_loop

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-subagent-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let read_file = read

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    f

let json_field name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let test_parallel_subagents () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config
        "{\"providers\":{\"ninfer-jupiter\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"nemochonk-nano\"}]}}}";
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"subagent reply\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "OCAML_AGENT_MODELS" config;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      let output =
        ok
          (Subagent.execute ~session_dir:directory ~parent_id:"parent"
             ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
             ["one"; "two"; "three"; "four"; "five"])
      in
      for index = 1 to 5 do
        assert (contains output.Tool.stdout (Printf.sprintf "[Task %d]" index))
      done;
      assert (contains output.Tool.stdout "subagent reply");
      let sessions =
        Sys.readdir directory
        |> Array.to_list
        |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
      in
      assert (List.length sessions = 5);
      let failing_curl = Filename.concat directory "failing-curl" in
      write failing_curl "#!/bin/sh\nprintf 'simulated failure\\n' >&2\nexit 22\n";
      Unix.chmod failing_curl 0o755;
      Unix.putenv "CURL" failing_curl;
      (match
         Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           ["fail"]
       with
       | Error error -> assert (contains error "simulated failure")
       | Ok _ -> failwith "failing subagent was accepted");
      Unix.putenv "CURL" curl;
      (match Subagent.execute ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config [] with
       | Error _ -> ()
       | Ok _ -> failwith "empty subagent tasks were accepted");
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "0";
      match Subagent.execute ~session_dir:directory ~parent_id:"parent"
              ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config ["x"]
      with
      | Error _ -> ()
      | Ok _ -> failwith "invalid subagent timeout was accepted")

let write_config directory =
  let config = Filename.concat directory "models.json" in
  write config
    "{\"providers\":{\"ninfer-jupiter\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"nemochonk-nano\"}]}}}";
  config

let write_curl directory name script =
  let curl = Filename.concat directory name in
  write curl script;
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl;
  curl

let model_response text calls =
  let call_json (id, name, arguments) =
    `Assoc
      ["id", `String id; "type", `String "function";
       "function",
       `Assoc
         ["name", `String name;
          "arguments", `String (Yojson.Basic.to_string arguments)]]
  in
  `Assoc
    ["choices",
     `List
       [`Assoc
          ["message",
           `Assoc
             ["role", `String "assistant"; "content", `String text;
              "tool_calls", `List (List.map call_json calls)]]]]

let write_sequence_curl directory responses =
  assert (responses <> []);
  let sequence_dir = Filename.concat directory "sequence" in
  Unix.mkdir sequence_dir 0o755;
  List.iteri
    (fun index response ->
      write (Filename.concat sequence_dir (Printf.sprintf "response-%d.json" (index + 1)))
        (Yojson.Basic.to_string response))
    responses;
  let curl = Filename.concat directory "sequence-curl" in
  write curl
    "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncount=0\nif [ -f \"$CURL_SEQUENCE_DIR/count\" ]; then count=$(cat \"$CURL_SEQUENCE_DIR/count\"); fi\ncount=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_SEQUENCE_DIR/count\"\ncp \"$request\" \"$CURL_SEQUENCE_DIR/request-$count.json\"\nif [ -f \"$CURL_SEQUENCE_DIR/response-$count.json\" ]; then\n  cp \"$CURL_SEQUENCE_DIR/response-$count.json\" \"$out\"\nelse\n  cp \"$CURL_SEQUENCE_DIR/response-$(ls \"$CURL_SEQUENCE_DIR\"/response-*.json | wc -l)\" \"$out\"\nfi\n";
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl;
  Unix.putenv "CURL_SEQUENCE_DIR" sequence_dir;
  sequence_dir

let write_nested_curl ?(grandchild_action = "") directory =
  let count_dir = Filename.concat directory "nested-count" in
  Unix.mkdir count_dir 0o755;
  let log = Filename.concat directory "nested-env.log" in
  let nested_call =
    model_response ""
      [ "nested-call", "subagent",
        `Assoc
          ["tasks", `List [`String "grandchild task"];
           "tools", `List [`String "read_file"]] ]
    |> Yojson.Basic.to_string
  in
  let grandchild_reply =
    model_response "grandchild done" [] |> Yojson.Basic.to_string
  in
  let child_reply = model_response "child done" [] |> Yojson.Basic.to_string in
  let curl = Filename.concat directory "nested-curl" in
  let script =
    "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ndepth=${OCAML_AGENT_SUBAGENT_DEPTH:-0}\nlineage=${OCAML_AGENT_SUBAGENT_LINEAGE:-}\nmax_depth=${OCAML_AGENT_SUBAGENT_MAX_DEPTH:-}\ntimeout=${OCAML_AGENT_SUBAGENT_TIMEOUT:-}\nprintf 'depth=%s lineage=%s max=%s timeout=%s\\n' \"$depth\" \"$lineage\" \"$max_depth\" \"$timeout\" >> \"$NESTED_LOG\"\ncount_file=\"$NESTED_COUNT_DIR/count-$depth\"\ncount=0\nif [ -f \"$count_file\" ]; then count=$(cat \"$count_file\"); fi\ncount=$((count + 1))\nprintf '%s' \"$count\" > \"$count_file\"\ncp \"$request\" \"$NESTED_COUNT_DIR/request-$depth-$count.json\"\nif [ \"$depth\" = \"2\" ]; then\n" ^ grandchild_action ^ "  printf '%s' '" ^ grandchild_reply ^ "' > \"$out\"\nelif [ \"$depth\" = \"1\" ] && [ \"$count\" = \"1\" ]; then\n  printf '%s' '" ^ nested_call ^ "' > \"$out\"\nelse\n  printf '%s' '" ^ child_reply ^ "' > \"$out\"\nfi\n"
  in
  write curl script;
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl;
  Unix.putenv "NESTED_COUNT_DIR" count_dir;
  Unix.putenv "NESTED_LOG" log;
  count_dir, log

let use_fake_sandbox directory =
  let sandbox = Filename.concat directory "fake-sandbox" in
  write sandbox
    "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
  Unix.chmod sandbox 0o755;
  Unix.putenv "OCAML_AGENT_SANDBOX" sandbox

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let test_subagent_timeout_kills_child () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "slow-curl" "#!/bin/sh\nsleep 5\n"
      in
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "1";
      expect_error "subagent timed out"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           [ "slow" ]))

let test_subagent_signal_kill () =
  (* The script kills its parent: complete_detailed execs curl directly
     from the forked subagent child, so $PPID is the child itself. *)
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "kill-curl" "#!/bin/sh\nkill -KILL $PPID\n"
      in
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      (* WSIGNALED decoding is runtime-specific (SIGKILL reports as -7 on
         this OCaml build), so pin the branch, not the number. *)
      expect_error "subagent killed by signal"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           [ "doomed" ]))

let test_subagent_invalid_timeout_values () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "ok-curl"
          "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n"
      in
      List.iter
        (fun timeout ->
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" timeout;
          expect_error "OCAML_AGENT_SUBAGENT_TIMEOUT must be a positive integer"
            (Subagent.execute ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               [ "x" ]))
        [ "abc"; "-1"; "" ])

let test_subagent_first_error_aborts_later_batches () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "selective-curl"
          "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\nif grep -q '\"content\":\"one\"' \"$request\"; then\n  printf '%s' 'failure for one' >&2\n  exit 22\nfi\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n"
      in
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      expect_error "failure for one"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           [ "one"; "two"; "three"; "four"; "five" ]);
      let sessions =
        Sys.readdir directory
        |> Array.to_list
        |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
      in
      assert (List.length sessions = 4))

let test_subagent_child_create_failure () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "ok-curl"
          "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n"
      in
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      let blocked = Filename.concat directory "blocked" in
      write blocked "not a directory";
      expect_error (Unix.error_message Unix.ENOTDIR)
        (Subagent.execute ~session_dir:blocked ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           [ "x" ]))

let test_subagent_endpoint_load_failure_stays_in_child () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config
        "{\"providers\":{\"ninfer-jupiter\":{\"baseUrl\":\"ftp://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"nemochonk-nano\"}]}}}";
      let invoked = Filename.concat directory "curl-invoked" in
      let _ = write_curl directory "ok-curl" "#!/bin/sh\n: > \"$CURL_INVOKED\"\n" in
      Unix.putenv "CURL_INVOKED" invoked;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      expect_error
        "subagent exited with status 1: model baseUrl must use http or https"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           [ "x" ]);
      assert (not (Sys.file_exists invoked)))

let test_subagent_child_model_load_failure () =
  (* An unconfigured model fails in the child before any curl runs;
     the parent reports the child's error detail. *)
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let invoked = Filename.concat directory "curl-invoked" in
      let _ =
        write_curl directory "ok-curl"
          "#!/bin/sh\n: > \"$CURL_INVOKED\"\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n"
      in
      Unix.putenv "CURL_INVOKED" invoked;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      expect_error
        "subagent exited with status 1: model provider is not present in models.json"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"mistral/mistral-large" ~models_path:config
           [ "x" ]);
      expect_error ("subagent exited with status 1: " ^ Filename.concat directory "missing.json")
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano"
           ~models_path:(Filename.concat directory "missing.json")
           [ "x" ]);
      assert (not (Sys.file_exists invoked)))

let test_subagent_default_has_no_tool_schemas () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let sequence_dir =
        write_sequence_curl directory [model_response "tool-less reply" []]
      in
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      let output =
        with_env "OCAML_AGENT_SUBAGENT_MAX_TURNS" (Some "invalid") (fun () ->
            ok
              (Subagent.execute ~session_dir:directory ~parent_id:"parent"
                 ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                 ["work"]))
      in
      assert (output.Tool.stdout = "[Task 1]\ntool-less reply");
      let request =
        Yojson.Basic.from_string
          (read (Filename.concat sequence_dir "request-1.json"))
      in
      assert (json_field "tools" request = None))

let test_subagent_allowed_tools_metadata_and_isolation () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let parent_workspace = Store.workspace_path directory "parent" in
      write (Filename.concat parent_workspace "parent.txt") "parent";
      let allowed = ["shell"; "read_file"; "write_file"; "edit_file"] in
      let responses =
        [ model_response ""
            [ "shell-call", "shell",
              `Assoc ["command", `String "printf shell > shell.txt"];
              "write-call", "write_file",
              `Assoc ["path", `String "note.txt"; "content", `String "old"];
              "read-call", "read_file", `Assoc ["path", `String "shell.txt"];
              "edit-call", "edit_file",
              `Assoc
                ["path", `String "note.txt"; "oldText", `String "old";
                 "newText", `String "new"]];
          model_response "child done" [] ]
      in
      let sequence_dir = write_sequence_curl directory responses in
      use_fake_sandbox directory;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "5";
      let call =
        { Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools", `List (List.map (fun name -> `String name) allowed)] }
      in
      let output, details =
        ok
          (Tools.execute_with_models_detailed
             ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
             ~session_dir:directory ~id:"parent" ~call)
      in
      assert (output.Tool.stdout = "[Task 1]\nchild done");
      let details =
        match details with
        | Some details -> details
        | None -> failwith "subagent result details are missing"
      in
      let children =
        match json_field "children" details with
        | Some (`List children) -> children
        | _ -> failwith "subagent child metadata is missing"
      in
      assert (List.length children = 1);
      let child = List.hd children in
      let id =
        match json_field "id" child with
        | Some (`String id) -> id
        | _ -> failwith "subagent child id is missing"
      in
      let capabilities =
        match json_field "capabilities" child with
        | Some (`List capabilities) -> capabilities
        | _ -> failwith "subagent capabilities are missing"
      in
      assert (capabilities = List.map (fun name -> `String name) allowed);
      let workspace = Store.workspace_path directory id in
      assert (read (Filename.concat workspace "shell.txt") = "shell");
      assert (read (Filename.concat workspace "note.txt") = "new");
      assert (read (Filename.concat parent_workspace "parent.txt") = "parent");
      assert (not (Sys.file_exists (Filename.concat parent_workspace "shell.txt")));
      let _ = ok (Store.read ~session_dir:directory ~id) in
      let session = read (Store.session_path directory id) in
      let read_result =
        session
        |> String.split_on_char '\n'
        |> List.find_opt (fun line -> contains line "\"toolName\":\"read_file\"")
      in
      (match read_result with
       | Some line -> assert (contains line "\"text\":\"shell\"")
       | None -> failwith "read_file result is missing from the child session");
      let request =
        Yojson.Basic.from_string
          (read (Filename.concat sequence_dir "request-1.json"))
      in
      let request_tools =
        match json_field "tools" request with
        | Some (`List tools) -> tools
        | _ -> failwith "child model request has no filtered tools"
      in
      let request_names =
        List.filter_map
          (fun schema ->
            match json_field "function" schema with
            | Some function_json -> (
              match json_field "name" function_json with
              | Some (`String name) -> Some name
              | _ -> None)
            | None -> None)
          request_tools
      in
      assert (request_names = allowed);
      assert (not (List.mem "web_search" request_names));
      assert (not (List.mem "subagent" request_names)))

let test_subagent_disallowed_call_is_returned_to_child () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let responses =
        [ model_response ""
            [ "bad-write", "write_file",
              `Assoc ["path", `String "forbidden.txt"; "content", `String "bad"] ];
          model_response "recovered" [] ]
      in
      let _ = write_sequence_curl directory responses in
      use_fake_sandbox directory;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "5";
      let call =
        { Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools", `List [`String "shell"]] }
      in
      let output, details =
        ok
          (Tools.execute_with_models_detailed
             ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
             ~session_dir:directory ~id:"parent" ~call)
      in
      assert (output.Tool.stdout = "[Task 1]\nrecovered");
      let details =
        match details with
        | Some details -> details
        | None -> failwith "subagent result details are missing"
      in
      let child =
        match json_field "children" details with
        | Some (`List [child]) -> child
        | _ -> failwith "expected one subagent child"
      in
      let id =
        match json_field "id" child with
        | Some (`String id) -> id
        | _ -> failwith "subagent child id is missing"
      in
      let workspace = Store.workspace_path directory id in
      assert (not (Sys.file_exists (Filename.concat workspace "forbidden.txt")));
      let session = read (Store.session_path directory id) in
      assert (contains session "subagent tool is not allowed: write_file");
      assert (contains session "\"isError\":true"))

let test_subagent_tool_turn_limit_and_validation () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_sequence_curl directory
          [model_response ""
             ["call", "shell", `Assoc ["command", `String "true"]]]
      in
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "1";
      let call =
        { Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools", `List [`String "shell"]] }
      in
      expect_error "tool loop exceeded 1 model turns"
        (Tools.execute_with_models_detailed
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           ~session_dir:directory ~id:"parent" ~call);
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "0";
      expect_error "OCAML_AGENT_SUBAGENT_MAX_TURNS must be a positive integer"
        (Tools.execute_with_models_detailed
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           ~session_dir:directory ~id:"parent" ~call);
      expect_error "nested subagent delegation is not allowed"
        (Subagent.execute ~tools:["subagent"] ~session_dir:directory
           ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
           ["x"]))

let run_subagent_result_write_failure_case () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          use_fake_sandbox directory;
          let marker = Filename.concat directory "sabotaged-result-path" in
          Unix.putenv "RESULT_MARKER" marker;
          let command =
            "for path in \"$TMPDIR\"/ocaml-agent-subagent-result*.txt; do " ^
            "if [ -f \"$path\" ]; then rm -f \"$path\"; mkdir \"$path\"; " ^
            "printf '%s' \"$path\" > \"$RESULT_MARKER\"; fi; done"
          in
          let _ =
            write_sequence_curl directory
              [ model_response ""
                  [ "sabotage", "shell",
                    `Assoc ["command", `String command] ];
                model_response "unreachable" [] ]
          in
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "5";
          let call =
            { Model.id = "parent-call"; name = "subagent";
              arguments =
                `Assoc
                  ["tasks", `List [`String "work"];
                   "tools", `List [`String "shell"]] }
          in
          let result =
            Tools.execute_with_models_detailed
              ~provider_model:"ninfer-jupiter/nemochonk-nano"
              ~models_path:config ~session_dir:directory ~id:"parent" ~call
          in
          expect_error "subagent could not write child result" result;
          let sabotaged = read marker in
          assert ((Unix.lstat sabotaged).Unix.st_kind = Unix.S_DIR);
          Unix.rmdir sabotaged))

(* Exec a fresh process because Filename caches TMPDIR at startup. Its unique
   temp directory keeps the sabotage away from parallel subagent tests. *)
let test_subagent_result_write_failure_is_observable () =
  with_temp_dir (fun directory ->
      let tmp = Filename.concat directory "tmp" in
      Unix.mkdir tmp 0o755;
      let pid = Unix.fork () in
      if pid = 0 then (
        try
          Unix.putenv "TMPDIR" tmp;
          Unix.putenv "OCAML_AGENT_TEST_SUBAGENT_RESULT_WRITE_FAILURE" "1";
          Unix.execv (Unix.realpath Sys.executable_name) Sys.argv
        with _ -> Unix._exit 127)
      else if pid < 0 then failwith "could not fork write-failure test"
      else
        let _, status = Unix.waitpid [] pid in
        assert (status = Unix.WEXITED 0))

let test_subagent_child_uses_system_prompt () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let prompt = Filename.concat directory "system.md" in
      write prompt "subagent system marker";
      let request_log = Filename.concat directory "request.json" in
      let _ =
        write_curl directory "prompt-curl"
          "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"${request#@}\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"subagent reply\"}}]}' > \"$out\"\n"
      in
      Unix.putenv "CURL_REQUEST_LOG" request_log;
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" prompt;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      let output =
        ok
          (Subagent.execute ~session_dir:directory ~parent_id:"parent"
             ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
             ["one"])
      in
      assert (contains output.Tool.stdout "subagent reply");
      let request = read_file request_log in
      assert (contains request "subagent system marker");
      assert (contains request "\"role\":\"system\""))

let test_subagent_child_prompt_load_failure () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let invoked = Filename.concat directory "curl-invoked" in
      let _ = write_curl directory "ok-curl" "#!/bin/sh\n: > \"$CURL_INVOKED\"\n" in
      let missing = Filename.concat directory "missing-subagent-prompt.md" in
      Unix.putenv "CURL_INVOKED" invoked;
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" missing;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      expect_error
        ("subagent exited with status 1: " ^ missing)
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config ["x"]);
      assert (not (Sys.file_exists invoked)))

let test_subagent_profile_selection () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = Filename.concat directory "models.json" in
          write config
            "{\"providers\":{\"ninfer-jupiter\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"nemochonk-nano\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"high\"}}]}}}";
          Unix.putenv "OCAML_AGENT_PROFILES"
            "{\"routine\":{\"provider\":\"ninfer-jupiter\",\"model\":\"nemochonk-nano\",\"thinking\":\"medium\"}}";
          Unix.putenv "OCAML_AGENT_PROFILE" "";
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          let request_log = Filename.concat directory "request.log" in
          let curl = Filename.concat directory "fake-curl" in
          write curl
            "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"profile child\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          Unix.putenv "CURL_REQUEST_LOG" request_log;
          let output =
            ok
              (Subagent.execute_with_options ~profile:(Some "routine") ~thinking:None
                 ~session_dir:directory ~parent_id:"parent" ~provider_model:""
                 ~models_path:config ~tasks:["profile task"])
          in
          assert (contains output.Tool.stdout "profile child");
          assert
            (contains (ok (Ocaml_agent.Util.read_text request_log))
               "\"reasoning_effort\":\"high\"");
          (match
             Subagent.execute_with_options ~profile:(Some "missing") ~thinking:None
               ~session_dir:directory ~parent_id:"parent" ~provider_model:""
               ~models_path:config ~tasks:["unknown"]
           with
           | Error error -> assert (contains error "unknown model profile")
           | Ok _ -> failwith "unknown subagent profile was accepted");
          (match
             Subagent.execute_with_options ~profile:None ~thinking:(Some "HIGH")
               ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               ~tasks:["bad thinking"]
           with
           | Error error -> assert (contains error "unsupported thinking level")
           | Ok _ -> failwith "unsupported subagent thinking was accepted");
          (match
             Subagent.execute_with_options ~profile:(Some "BAD!!") ~thinking:None
               ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               ~tasks:["invalid profile"]
           with
           | Error error -> assert (contains error "invalid profile name")
           | Ok _ -> failwith "invalid subagent profile was accepted");
          (match
             Subagent.execute_with_options ~profile:(Some "missing") ~thinking:None
               ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               ~tasks:["unknown profile"]
           with
           | Error error -> assert (contains error "unknown model profile")
           | Ok _ -> failwith "unknown subagent profile was accepted");
          let valid =
            ok
              (Subagent.execute_with_options ~profile:(Some "routine") ~thinking:None
                 ~session_dir:directory ~parent_id:"parent"
                 ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                 ~tasks:["valid profile"])
          in
          assert (contains valid.Tool.stdout "profile child");
          let child_usage_metadata =
            Sys.readdir directory
            |> Array.to_list
            |> List.exists (fun name ->
                 if not (Filename.check_suffix name ".jsonl") then false
                 else
                   let text =
                     ok
                       (Ocaml_agent.Util.read_text
                          (Filename.concat directory name))
                   in
                   contains text "\"type\":\"usage\""
                   && contains text "\"profile\":\"routine\""
                   && contains text "\"thinking\":\"medium\"")
          in
          assert child_usage_metadata))

let test_subagent_allowlist_profile_prompt_and_skills () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "combined-models.json" in
      write config
        "{\"providers\":{\"ninfer-jupiter\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"nemochonk-nano\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"high\"}}]}}}";
      let prompt = Filename.concat directory "combined-system.md" in
      write prompt "combined subagent system marker";
      let root = Filename.concat directory "combined-skills" in
      Unix.mkdir root 0o755;
      let demo = Filename.concat root "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      Unix.putenv "OCAML_AGENT_PROFILES"
        "{\"routine\":{\"provider\":\"ninfer-jupiter\",\"model\":\"nemochonk-nano\",\"thinking\":\"medium\"}}";
      Unix.putenv "OCAML_AGENT_PROFILE" "";
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" prompt;
      Unix.putenv "OCAML_AGENT_SKILLS" root;
      let memory_root = Filename.concat directory "combined-memory" in
      Unix.mkdir memory_root 0o755;
      write (Filename.concat memory_root "MEMORY.md") "combined memory marker";
      Unix.putenv "OCAML_AGENT_MEMORY" memory_root;
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "5";
      let sequence_dir =
        write_sequence_curl directory
          [ model_response ""
              [ "skill-call", "skill_list", `Assoc [] ];
            model_response ""
              [ "memory-call", "memory_read",
                `Assoc ["target", `String "long_term"] ];
            model_response "combined child" [] ]
      in
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let call =
        { Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools",
               `List [`String "skill_list"; `String "memory_read";
                      `String "session_list"];
               "profile", `String "routine"; "thinking", `String "medium";
               "timeout_seconds", `Int 5] }
      in
      let output, details =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"" ~models_path:config
             ~session_dir:directory ~id:"parent" ~call)
      in
      assert (contains output.Tool.stdout "combined child");
      let details =
        match details with
        | Some details -> details
        | None -> failwith "combined subagent details are missing"
      in
      let children =
        match json_field "children" details with
        | Some (`List children) -> children
        | _ -> failwith "combined subagent children are missing"
      in
      let child = List.hd children in
      assert (json_field "profile" child = Some (`String "routine"));
      assert (json_field "thinking" child = Some (`String "medium"));
      assert (json_field "timeout_seconds" details = Some (`Int 5));
      assert (json_field "timeout_seconds" child = Some (`Int 5));
      let capabilities =
        match json_field "capabilities" child with
        | Some (`List capabilities) -> capabilities
        | _ -> failwith "combined subagent capabilities are missing"
      in
      assert
        (capabilities =
           [`String "skill_list"; `String "memory_read"; `String "session_list"]);
      let first_request =
        Yojson.Basic.from_string (read (Filename.concat sequence_dir "request-1.json"))
      in
      let first_text = Yojson.Basic.to_string first_request in
      assert (contains first_text "combined subagent system marker");
      assert (contains first_text "- demo: Demo skill");
      assert (contains first_text "\"skill_list\"");
      assert (contains first_text "\"memory_read\"");
      assert (contains first_text "\"session_list\"");
      assert (not (contains first_text "\"subagent\""));
      let second_request =
        Yojson.Basic.from_string (read (Filename.concat sequence_dir "request-2.json"))
      in
      let second_text = Yojson.Basic.to_string second_request in
      assert (contains second_text "combined subagent system marker");
      assert (contains second_text "- demo: Demo skill");
      let third_request =
        Yojson.Basic.from_string (read (Filename.concat sequence_dir "request-3.json"))
      in
      let third_text = Yojson.Basic.to_string third_request in
      assert (contains third_text "combined subagent system marker");
      assert (contains third_text "- demo: Demo skill");
      assert (contains third_text "combined memory marker");
      let child_id =
        match json_field "id" child with
        | Some (`String id) -> id
        | _ -> failwith "combined subagent child id is missing"
      in
      let child_session = read (Store.session_path directory child_id) in
      assert (contains child_session "\"type\":\"usage\"");
      assert (contains child_session "\"profile\":\"routine\"");
      assert (contains child_session "\"thinking\":\"medium\"");
      let _ =
        write_curl directory "default-curl"
          "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  if [ \"$1\" = \"--output\" ]; then out=$2; shift 2; else shift; fi\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"default child\"}}]}' > \"$out\"\n"
      in
      Unix.putenv "OCAML_AGENT_PROFILE" "routine";
      let _, default_details =
        ok
          (Subagent.execute_detailed ~session_dir:directory ~parent_id:"parent"
             ~provider_model:"" ~models_path:config ["default profile"])
      in
      let default_children =
        match json_field "children" default_details with
        | Some (`List children) -> children
        | _ -> failwith "default-profile child metadata is missing"
      in
      let default_child = List.hd default_children in
      let default_profile = json_field "profile" default_child in
      let default_thinking = json_field "thinking" default_child in
      assert (default_profile = Some (`String "routine"));
      assert (default_thinking = Some (`String "medium")))

let test_subagent_direct_provider_details_use_effective_off () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "direct-off-curl"
          "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  if [ \"$1\" = \"--output\" ]; then out=$2; shift 2; else shift; fi\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"direct child\"}}]}' > \"$out\"\n"
      in
      Unix.putenv "OCAML_AGENT_PROFILE" "";
      Unix.putenv "OCAML_AGENT_PROFILES" "";
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let _, details =
        ok
          (Subagent.execute_detailed ~session_dir:directory ~parent_id:"parent"
             ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
             ["work"])
      in
      let children =
        match json_field "children" details with
        | Some (`List children) -> children
        | _ -> failwith "direct-provider child metadata is missing"
      in
      let child = List.hd children in
      assert (json_field "profile" child = Some `Null);
      assert (json_field "thinking" child = Some (`String "off")))

let test_subagent_default_depth_rejects_nested_allowlist () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let marker = Filename.concat directory "must-not-spawn" in
          let _ =
            write_curl directory "nested-default-curl"
              ("#!/bin/sh\n: > " ^ marker ^ "\n")
          in
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          let call =
            { Model.id = "parent-call"; name = "subagent";
              arguments =
                `Assoc
                  ["tasks", `List [`String "work"];
                   "tools", `List [`String "subagent"]] }
          in
          expect_error "nested subagent delegation is not allowed"
            (Tools.execute_with_models_detailed
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call);
          assert (not (Sys.file_exists marker))))

let test_subagent_depth_exhaustion_rejects_before_spawn () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let marker = Filename.concat directory "must-not-spawn" in
          let _ =
            write_curl directory "depth-exhausted-curl"
              ("#!/bin/sh\n: > " ^ marker ^ "\n")
          in
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          List.iter
            (fun (max_depth, depth, lineage, parent_id) ->
              Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" max_depth;
              Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" depth;
              Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" lineage;
              expect_error "subagent depth limit reached"
                (Subagent.execute ~session_dir:directory ~parent_id
                   ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                   ["work"]);
              assert (not (Sys.file_exists marker)))
            [("1", "1", "parent,child", "child");
             ("2", "2", "root,child,grandchild", "grandchild")];
          let sessions =
            Sys.readdir directory
            |> Array.to_list
            |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
          in
          assert (sessions = [])))

let test_subagent_cycle_and_environment_validation () =
  Test_support.run_isolated (fun () ->
      expect_error "cycle/re-entry"
        (Subagent_depth.child_context ~parent_id:"root" ~child_id:"root"
           ~depth:0 ~lineage:[]);
      expect_error "cycle/re-entry"
        (Subagent_depth.child_context ~parent_id:"root" ~child_id:"ancestor"
           ~depth:1 ~lineage:["root"; "ancestor"]);
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "1";
      Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "child,root";
      expect_error "cycle/re-entry"
        (Subagent_depth.current_context ~parent_id:"child");
      Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "child,child";
      expect_error "cycle/re-entry"
        (Subagent_depth.current_context ~parent_id:"child");
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "0";
      expect_error "OCAML_AGENT_SUBAGENT_MAX_DEPTH must be a positive integer"
        (Subagent_depth.max_depth ());
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "-1";
      expect_error "OCAML_AGENT_SUBAGENT_DEPTH must be a non-negative integer"
        (Subagent_depth.current_depth ());
      Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
      Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "root,,child";
      expect_error "OCAML_AGENT_SUBAGENT_LINEAGE must be a comma-separated list"
        (Subagent_depth.current_lineage ()))

let test_subagent_lineage_invariant_validation () =
  Test_support.run_isolated (fun () ->
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "1";
      Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
      expect_error "lineage invariant"
        (Subagent_depth.current_context ~parent_id:"child");
      expect_error "lineage invariant"
        (Subagent_depth.child_context ~parent_id:"child" ~child_id:"grandchild"
           ~depth:1 ~lineage:[]);
      Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "root,other,child";
      expect_error "lineage invariant"
        (Subagent_depth.current_context ~parent_id:"child");
      Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
      Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "root";
      expect_error "root lineage must be empty"
        (Subagent_depth.current_context ~parent_id:"root");
      Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
      assert
        (Subagent_depth.current_context ~parent_id:"root" = Ok (0, 2, [])))

let test_subagent_nested_depth_lineage_and_metadata () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let count_dir, log = write_nested_curl directory in
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "5";
          Unix.putenv "OCAML_AGENT_PROFILE" "";
          Unix.putenv "OCAML_AGENT_PROFILES" "";
          let call =
            { Model.id = "parent-call"; name = "subagent";
              arguments =
                `Assoc
                  ["tasks", `List [`String "root task"];
                   "tools", `List [`String "subagent"]] }
          in
          let output, details =
            ok
              (Tools.execute_with_models_detailed
                 ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                 ~session_dir:directory ~id:"parent" ~call)
          in
          assert (output.Tool.stdout = "[Task 1]\nchild done");
          let details = match details with Some value -> value | None -> failwith "details missing" in
          assert (json_field "depth" details = Some (`Int 0));
          assert (json_field "max_depth" details = Some (`Int 2));
          assert (json_field "lineage" details = Some (`List []));
          assert (json_field "parent" details = Some (`String "parent"));
          assert
            (json_field "allowed_tools" details = Some (`List [`String "subagent"]));
          assert (json_field "timeout_seconds" details = Some (`Int 10));
          let child =
            match json_field "children" details with
            | Some (`List [child]) -> child
            | _ -> failwith "expected one root child"
          in
          let child_id =
            match json_field "id" child with
            | Some (`String id) -> id
            | _ -> failwith "child id missing"
          in
          assert (json_field "depth" child = Some (`Int 1));
          assert (json_field "parent" child = Some (`String "parent"));
          assert
            (json_field "lineage" child
             = Some (`List [`String "parent"; `String child_id]));
          assert
            (json_field "capabilities" child = Some (`List [`String "subagent"]));
          assert (json_field "timeout_seconds" child = Some (`Int 10));
          let child_session = read (Store.session_path directory child_id) in
          assert (contains child_session "\"depth\":2");
          assert (contains child_session ("\"parent\":\"" ^ child_id ^ "\""));
          assert (contains child_session "\"capabilities\":[\"read_file\"]");
          assert (contains child_session "\"timeout_seconds\":10");
          let session_ids =
            Sys.readdir directory
            |> Array.to_list
            |> List.filter_map (fun name ->
                   if Filename.check_suffix name ".jsonl" then
                     Some (Filename.chop_suffix name ".jsonl")
                   else None)
          in
          assert (List.length session_ids = 3);
          let grandchild_id =
            List.find (fun id -> id <> "parent" && id <> child_id) session_ids
          in
          let environment_log = read log in
          assert
            (contains environment_log
               ("depth=1 lineage=parent," ^ child_id ^ " max=2 timeout=10"));
          assert
            (contains environment_log
               ("depth=2 lineage=parent," ^ child_id ^ "," ^ grandchild_id
                ^ " max=2 timeout=10"));
          let grandchild_request =
            Yojson.Basic.from_string
              (read (Filename.concat count_dir "request-2-1.json"))
            |> Yojson.Basic.to_string
          in
          assert (contains grandchild_request "\"name\":\"read_file\"");
          assert (not (contains grandchild_request "\"name\":\"subagent\""))))

let read_proc_line path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> Some (input_line channel))
  with Sys_error _ | End_of_file -> None

let test_subagent_grandchild_depth_exhaustion_through_tools () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let marker = Filename.concat directory "must-not-spawn" in
          let _ =
            write_curl directory "grandchild-tools-curl"
              ("#!/bin/sh\n: > " ^ marker ^ "\n")
          in
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "2";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "root,child,grandchild";
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          let call =
            { Model.id = "grandchild-call"; name = "subagent";
              arguments = `Assoc ["tasks", `List [`String "work"]] }
          in
          expect_error "subagent depth limit reached"
            (Tools.execute_with_models_detailed
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               ~session_dir:directory ~id:"grandchild" ~call);
          assert (not (Sys.file_exists marker))))

let test_subagent_child_summary_depth () =
  Test_support.run_isolated (fun () ->
      Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "1";
      let call =
        { Model.id = "child-call"; name = "subagent";
          arguments = `Assoc ["tasks", `List [`String "work"]] }
      in
      let output =
        { Tool.stdout = ""; stderr = ""; exit_code = 0; truncated = false }
      in
      assert
        (Ocaml_agent.Agent_loop.tool_result_summary call output
         = Some "subagent tasks=1 depth=1 max_depth=2 (ok)"))

let test_subagent_custom_capability_preserves_nested_guard () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "5";
          Unix.putenv "OCAML_AGENT_PROFILE" "";
          Unix.putenv "OCAML_AGENT_PROFILES" "";
          let _ =
            write_sequence_curl directory
              [ model_response ""
                  [ "nested", "subagent",
                    `Assoc ["tasks", `List [`String "must-not-spawn"]] ];
                model_response "custom guard recovered" [] ]
          in
          let base = ok (Tools.subagent_capability ~tools:["subagent"]) in
          let custom =
            { Agent_loop.schemas = base.Agent_loop.schemas;
              execute_detailed =
                (fun ~provider_model ~models_path ~session_dir ~id ~call ->
                  ignore (provider_model, models_path, session_dir, id, call);
                  Error "custom nested guard");
              output_text = base.Agent_loop.output_text }
          in
          let output, _ =
            ok
              (Subagent.execute_detailed ~tools:["subagent"]
                 ~tool_capability:custom ~session_dir:directory ~parent_id:"parent"
                 ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                 ["work"])
          in
          assert (contains output.Tool.stdout "custom guard recovered");
          let sessions =
            Sys.readdir directory
            |> Array.to_list
            |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
          in
          assert (List.length sessions = 1);
          let session = read (Filename.concat directory (List.hd sessions)) in
          assert (contains session "custom nested guard")))

let process_is_live pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  match read_proc_line path with
  | None -> false
  | Some stat -> (
    match String.rindex_opt stat ')' with
    | None -> true
    | Some close ->
      let rest =
        String.sub stat (close + 1) (String.length stat - close - 1)
        |> String.trim
      in
      if rest = "" then true
      else
        match rest.[0] with
        | 'Z' | 'X' | 'x' -> false
        | _ -> true)

let read_pid path = int_of_string (String.trim (read path))

let cleanup_pid_file path =
  if Sys.file_exists path then (
    let pid = read_pid path in
    if process_is_live pid then (
      (try Unix.kill (-pid) Sys.sigkill with Unix.Unix_error _ -> ());
      (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ())))

let test_subagent_per_call_timeout_metadata_and_environment () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let log = Filename.concat directory "timeout-environment.log" in
          let response = model_response "override child" [] |> Yojson.Basic.to_string in
          let _ =
            write_curl directory "metadata-curl"
              ("#!/bin/sh\nprintf '%s\\n' \"${OCAML_AGENT_SUBAGENT_TIMEOUT:-}\" >> \"$TIMEOUT_ENV_LOG\"\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '" ^ response ^ "' > \"$out\"\n")
          in
          Unix.putenv "TIMEOUT_ENV_LOG" log;
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
          Unix.putenv "OCAML_AGENT_PROFILE" "";
          Unix.putenv "OCAML_AGENT_PROFILES" "";
          let run ?timeout_seconds () =
            Subagent.execute_detailed_with_options ?timeout_seconds ~profile:None
              ~thinking:None ~session_dir:directory ~parent_id:"parent"
              ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
              ["work"]
          in
          let assert_details expected result =
            let _, details = ok result in
            assert (json_field "timeout_seconds" details = Some (`Int expected));
            let child =
              match json_field "children" details with
              | Some (`List [child]) -> child
              | _ -> failwith "expected one subagent child"
            in
            assert (json_field "timeout_seconds" child = Some (`Int expected))
          in
          assert_details 5 (run ~timeout_seconds:5 ());
          assert (Sys.getenv_opt "OCAML_AGENT_SUBAGENT_TIMEOUT" = Some "10");
          assert_details 10 (run ());
          assert (read log = "10\n10\n");
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "0";
          assert_details 3 (run ~timeout_seconds:3 ());
          expect_error "OCAML_AGENT_SUBAGENT_TIMEOUT must be a positive integer"
            (run ());
          expect_error "timeout_seconds must be a positive integer"
            (Subagent.execute ~timeout_seconds:0 ~session_dir:directory
               ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               ["invalid"]);
          expect_error "timeout_seconds must be a positive integer"
            (Subagent.execute ~timeout_seconds:(-1) ~session_dir:directory
               ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
               ["invalid"])))

let test_subagent_per_call_timeout_kills_before_global () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          assert (Sys.file_exists "/proc/self/stat");
          let config = write_config directory in
          let pid_path = Filename.concat directory "slow-curl.pid" in
          let survived_path = Filename.concat directory "slow-curl.survived" in
          let _ =
            write_curl directory "override-slow-curl"
              "#!/bin/sh\nprintf '%s' \"$$\" > \"$SUBAGENT_TEST_PID\"\nsleep 5\nprintf survived > \"$SUBAGENT_TEST_SURVIVED\"\n"
          in
          Unix.putenv "SUBAGENT_TEST_PID" pid_path;
          Unix.putenv "SUBAGENT_TEST_SURVIVED" survived_path;
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
          Fun.protect
            ~finally:(fun () -> cleanup_pid_file pid_path)
            (fun () ->
              expect_error "subagent timed out"
                (Subagent.execute ~timeout_seconds:1 ~session_dir:directory
                   ~parent_id:"parent"
                   ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                   ["slow"]);
              assert (Sys.file_exists pid_path);
              let pid = read_pid pid_path in
              assert (not (process_is_live pid));
              assert (not (Sys.file_exists survived_path));
              assert (Sys.getenv_opt "OCAML_AGENT_SUBAGENT_TIMEOUT" = Some "10"))))

let test_subagent_per_call_timeout_allows_longer_than_global () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let response = model_response "long enough" [] |> Yojson.Basic.to_string in
          let _ =
            write_curl directory "override-long-curl"
              ("#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nsleep 2\nprintf '%s' '" ^ response ^ "' > \"$out\"\n")
          in
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "1";
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
          let output =
            ok
              (Subagent.execute ~timeout_seconds:5 ~session_dir:directory
                 ~parent_id:"parent"
                 ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                 ["slow but allowed"])
          in
          assert (contains output.Tool.stdout "long enough");
          assert (Sys.getenv_opt "OCAML_AGENT_SUBAGENT_TIMEOUT" = Some "1")))

let test_subagent_nested_timeout_kills_grandchild () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          assert (Sys.file_exists "/proc/self/stat");
          let config = write_config directory in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let grandchild_action =
            "printf '%s' \"$$\" > \"$NESTED_COUNT_DIR/curl.pid\"\n\
             printf '%s' \"$PPID\" > \"$NESTED_COUNT_DIR/grandchild.pid\"\n\
             sleep 10\n\
             printf survived > \"$NESTED_COUNT_DIR/survived\"\n"
          in
          let _ = write_nested_curl ~grandchild_action directory in
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
          Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
          Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "2";
          Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_TURNS" "5";
          Unix.putenv "OCAML_AGENT_PROFILE" "";
          Unix.putenv "OCAML_AGENT_PROFILES" "";
          let curl_pid_path = Filename.concat directory "nested-count/curl.pid" in
          let grandchild_pid_path =
            Filename.concat directory "nested-count/grandchild.pid"
          in
          Fun.protect
            ~finally:(fun () ->
              cleanup_pid_file curl_pid_path;
              cleanup_pid_file grandchild_pid_path)
            (fun () ->
              let call =
                { Model.id = "parent-call"; name = "subagent";
                  arguments =
                    `Assoc
                      ["tasks", `List [`String "root task"];
                       "tools", `List [`String "subagent"]] }
              in
              expect_error "subagent timed out"
                (Tools.execute_with_models_detailed
                   ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                   ~session_dir:directory ~id:"parent" ~call);
              assert (Sys.file_exists curl_pid_path);
              assert (Sys.file_exists grandchild_pid_path);
              let curl_pid = read_pid curl_pid_path in
              let grandchild_pid = read_pid grandchild_pid_path in
              assert (not (process_is_live curl_pid));
              assert (not (process_is_live grandchild_pid));
              assert (
                not
                  (Sys.file_exists
                     (Filename.concat directory "nested-count/survived"))))))

let test_subagent_inherits_project_attachment () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let project = Filename.concat directory "project" in
      let log = Filename.concat directory "project-environment" in
      Unix.mkdir project 0o755;
      let response = model_response "project child" [] |> Yojson.Basic.to_string in
      let _ =
        write_curl directory "project-curl"
          ("#!/bin/sh\nprintf '%s\\n' \"$OCAML_AGENT_PROJECT_DIR\" \"$OCAML_AGENT_PROJECT_READ_ONLY\" > \"$PROJECT_ENV_LOG\"\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '" ^ response ^ "' > \"$out\"\n")
      in
      with_env "OCAML_AGENT_PROJECT_DIR" (Some project) (fun () ->
        with_env "OCAML_AGENT_PROJECT_READ_ONLY" (Some "true") (fun () ->
          with_env "PROJECT_ENV_LOG" (Some log) (fun () ->
            Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "10";
            Unix.putenv "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "1";
            Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" "0";
            Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE" "";
            let output =
              ok
                (Subagent.execute ~session_dir:directory ~parent_id:"parent"
                   ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config
                   ["work"])
            in
            assert (contains output.Tool.stdout "project child");
            assert (read log = Unix.realpath project ^ "\ntrue\n");
            let sessions =
              Sys.readdir directory
              |> Array.to_list
              |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
            in
            assert (List.length sessions = 1);
            let path = Filename.concat directory (List.hd sessions) in
            let channel = open_in_bin path in
            let line =
              Fun.protect
                ~finally:(fun () -> close_in channel)
                (fun () -> input_line channel)
            in
            match Yojson.Basic.from_string line with
            | `Assoc fields ->
              assert
                (List.assoc_opt "projectDir" fields
                = Some (`String (Unix.realpath project)));
              assert (List.assoc_opt "projectReadOnly" fields = Some (`Bool true))
            | _ -> failwith "child session header is not an object"))))

let run_standard_tests () =
  Test_support.run_tests
    [ test_subagent_child_model_load_failure;
      test_subagent_child_uses_system_prompt;
      test_subagent_child_prompt_load_failure;
      test_subagent_endpoint_load_failure_stays_in_child;
      test_parallel_subagents;
      test_subagent_timeout_kills_child;
      test_subagent_signal_kill;
      test_subagent_invalid_timeout_values;
      test_subagent_first_error_aborts_later_batches;
      test_subagent_child_create_failure;
      test_subagent_profile_selection;
      test_subagent_allowlist_profile_prompt_and_skills;
      test_subagent_direct_provider_details_use_effective_off;
      test_subagent_default_has_no_tool_schemas;
      test_subagent_allowed_tools_metadata_and_isolation;
      test_subagent_disallowed_call_is_returned_to_child;
      test_subagent_tool_turn_limit_and_validation;
      test_subagent_result_write_failure_is_observable;
      test_subagent_default_depth_rejects_nested_allowlist;
      test_subagent_depth_exhaustion_rejects_before_spawn;
      test_subagent_cycle_and_environment_validation;
      test_subagent_lineage_invariant_validation;
      test_subagent_nested_depth_lineage_and_metadata;
      test_subagent_grandchild_depth_exhaustion_through_tools;
      test_subagent_child_summary_depth;
      test_subagent_custom_capability_preserves_nested_guard;
      test_subagent_per_call_timeout_metadata_and_environment;
      test_subagent_per_call_timeout_kills_before_global;
      test_subagent_per_call_timeout_allows_longer_than_global;
      test_subagent_nested_timeout_kills_grandchild;
      test_subagent_inherits_project_attachment ];
  print_endline "test_subagent: ok"

let () =
  if Sys.getenv_opt "OCAML_AGENT_TEST_SUBAGENT_RESULT_WRITE_FAILURE" = Some "1" then
    run_subagent_result_write_failure_case ()
  else
    run_standard_tests ()
