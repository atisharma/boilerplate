module Subagent = Boilerplate.Subagent
module Tool = Boilerplate.Tool
module Tools = Boilerplate.Tools
module Store = Boilerplate.Store
module Model = Boilerplate.Model
module Subagent_depth = Boilerplate.Subagent_depth
module Agent_loop = Boilerplate.Agent_loop
module Session = Boilerplate.Session

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let substring_index text fragment =
  let fragment_length = String.length fragment in
  let rec loop index =
    if index + fragment_length > String.length text then None
    else if String.sub text index fragment_length = fragment then Some index
    else loop (index + 1)
  in
  loop 0

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-subagent-test" "" in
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

let schema_names schemas =
  List.filter_map
    (fun schema ->
      match json_field "function" schema with
      | Some function_json -> (
        match json_field "name" function_json with
        | Some (`String name) -> Some name
        | _ -> None)
      | None -> None)
    schemas

let default_subagent_tool_names () =
  schema_names Tools.schemas
  |> List.filter (fun name -> name <> "subagent" && name <> "process")

let test_parallel_subagents () =
  assert (Subagent.active_count () = 0);
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"subagent reply\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "BOILERPLATE_MODELS" config;
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      let output =
        ok
          (Subagent.execute ~session_dir:directory ~parent_id:"parent"
             ~provider_model:"local/model-name" ~models_path:config
             ["one"; "two"; "three"; "four"; "five"])
      in
      assert (Subagent.active_count () = 0);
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
      List.iter
        (fun name ->
          let id = Filename.remove_extension name in
          let session = ok (Store.read ~session_dir:directory ~id) in
          match Session.subagent session with
          | Some marker ->
            assert (marker.Session.parent_id = "parent");
            assert (marker.Session.depth = 1)
          | None -> failwith ("subagent child session lacks header marker: " ^ id))
        sessions;
      let failing_curl = Filename.concat directory "failing-curl" in
      write failing_curl "#!/bin/sh\nprintf 'simulated failure\\n' >&2\nexit 22\n";
      Unix.chmod failing_curl 0o755;
      Unix.putenv "CURL" failing_curl;
      (match
         Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"local/model-name" ~models_path:config
           ["fail"]
       with
       | Error error -> assert (contains error "simulated failure")
       | Ok _ -> failwith "failing subagent was accepted");
      Unix.putenv "CURL" curl;
      (match Subagent.execute ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"local/model-name" ~models_path:config [] with
       | Error _ -> ()
       | Ok _ -> failwith "empty subagent tasks were accepted");
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "0";
      match Subagent.execute ~session_dir:directory ~parent_id:"parent"
              ~provider_model:"local/model-name" ~models_path:config ["x"]
      with
      | Error _ -> ()
      | Ok _ -> failwith "invalid subagent timeout was accepted")

let write_config directory =
  let config = Filename.concat directory "models.json" in
  write config
    "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
  config

let write_curl directory name script =
  let curl = Filename.concat directory name in
  write curl script;
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl;
  curl

let test_subagent_active_count_listener () =
  assert (Subagent.active_count () = 0);
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> Subagent.set_active_count_listener (fun _ -> ()))
        (fun () ->
          let config = write_config directory in
          ignore
            (write_curl directory "listener-curl"
               "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"subagent reply\"}}]}' > \"$out\"\n");
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let counts = ref [] in
          Subagent.set_active_count_listener (fun count ->
              counts := count :: !counts);
          ignore
            (ok
               (Subagent.execute ~session_dir:directory ~parent_id:"parent"
                  ~provider_model:"local/model-name" ~models_path:config ["one"]));
          assert (List.rev !counts = [1; 0]);
          assert (Subagent.active_count () = 0)))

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
    "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ndepth=${BOILERPLATE_SUBAGENT_DEPTH:-0}\nlineage=${BOILERPLATE_SUBAGENT_LINEAGE:-}\nmax_depth=${BOILERPLATE_SUBAGENT_MAX_DEPTH:-}\ntimeout=${BOILERPLATE_SUBAGENT_TIMEOUT:-}\nprintf 'depth=%s lineage=%s max=%s timeout=%s\\n' \"$depth\" \"$lineage\" \"$max_depth\" \"$timeout\" >> \"$NESTED_LOG\"\ncount_file=\"$NESTED_COUNT_DIR/count-$depth\"\ncount=0\nif [ -f \"$count_file\" ]; then count=$(cat \"$count_file\"); fi\ncount=$((count + 1))\nprintf '%s' \"$count\" > \"$count_file\"\ncp \"$request\" \"$NESTED_COUNT_DIR/request-$depth-$count.json\"\nif [ \"$depth\" = \"2\" ]; then\n" ^ grandchild_action ^ "  printf '%s' '" ^ grandchild_reply ^ "' > \"$out\"\nelif [ \"$depth\" = \"1\" ] && [ \"$count\" = \"1\" ]; then\n  printf '%s' '" ^ nested_call ^ "' > \"$out\"\nelse\n  printf '%s' '" ^ child_reply ^ "' > \"$out\"\nfi\n"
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
  Unix.putenv "BOILERPLATE_SANDBOX" sandbox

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
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "1";
      match
        Subagent.execute ~session_dir:directory ~parent_id:"parent"
          ~provider_model:"local/model-name" ~models_path:config [ "slow" ]
      with
      | Error error ->
        assert (contains error "subagent timed out");
        let child_ids =
          Sys.readdir directory |> Array.to_list
          |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
          |> List.map Filename.remove_extension
        in
        let source_id =
          match child_ids with
          | [source_id] -> source_id
          | _ -> failwith "expected one timed-out child session"
        in
        assert (contains error ("sessionId=" ^ source_id));
        assert (contains error "Resume with action");
        assert (contains error "retry with a longer timeout_seconds");
      | Ok _ -> failwith "timed-out subagent was accepted")

let test_subagent_signal_kill () =
  (* The script kills its parent: complete_detailed execs curl directly
     from the forked subagent child, so $PPID is the child itself. *)
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "kill-curl" "#!/bin/sh\nkill -KILL $PPID\n"
      in
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      (* WSIGNALED decoding is runtime-specific (SIGKILL reports as -7 on
         this OCaml build), so pin the branch, not the number. *)
      expect_error "subagent killed by signal"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"local/model-name" ~models_path:config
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
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" timeout;
          expect_error "BOILERPLATE_SUBAGENT_TIMEOUT must be a positive integer"
            (Subagent.execute ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"local/model-name" ~models_path:config
               [ "x" ]))
        [ "abc"; "-1"; "" ])

let test_subagent_first_error_aborts_later_batches () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ =
        write_curl directory "selective-curl"
          "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\nif grep -q '\"content\":\"one\"' \"$request\"; then\n  printf '%s' 'failure for one' >&2\n  exit 22\nfi\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n"
      in
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      expect_error "failure for one"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"local/model-name" ~models_path:config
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
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      let blocked = Filename.concat directory "blocked" in
      write blocked "not a directory";
      expect_error (Unix.error_message Unix.ENOTDIR)
        (Subagent.execute ~session_dir:blocked ~parent_id:"parent"
           ~provider_model:"local/model-name" ~models_path:config
           [ "x" ]))

let test_subagent_endpoint_load_failure_stays_in_child () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"ftp://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
      let invoked = Filename.concat directory "curl-invoked" in
      let _ = write_curl directory "ok-curl" "#!/bin/sh\n: > \"$CURL_INVOKED\"\n" in
      Unix.putenv "CURL_INVOKED" invoked;
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      expect_error
        "subagent exited with status 1: model baseUrl must use http or https"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"local/model-name" ~models_path:config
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
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      expect_error
        "subagent exited with status 1: model provider is not present in models.json"
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"mistral/mistral-large" ~models_path:config
           [ "x" ]);
      expect_error ("subagent exited with status 1: " ^ Filename.concat directory "missing.json")
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"local/model-name"
           ~models_path:(Filename.concat directory "missing.json")
           [ "x" ]);
      assert (not (Sys.file_exists invoked)))

let test_subagent_default_has_no_tool_schemas () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let sequence_dir =
        write_sequence_curl directory [model_response "tool-less reply" []]
      in
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      let output =
        with_env "BOILERPLATE_SUBAGENT_MAX_TURNS" (Some "invalid") (fun () ->
            ok
              (Subagent.execute ~session_dir:directory ~parent_id:"parent"
                 ~provider_model:"local/model-name" ~models_path:config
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
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
      let call =
        { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools", `List (List.map (fun name -> `String name) allowed)] }
      in
      let output, details =
        ok
          (Tools.execute_with_models_detailed
             ~provider_model:"local/model-name" ~models_path:config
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

let test_subagent_validation_inheritance () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let validator = Filename.concat directory "validation-reject.sh" in
      write validator
        "#!/bin/sh\nif grep -q 'bad' \"$1\"; then printf 'blocked content\\n' >&2; exit 1; fi\nexit 0\n";
      Unix.chmod validator 0o755;
      let validation_json =
        `Assoc
          [ "reject",
            `Assoc
              [ "block", `Bool true;
                "extensions", `List [ `String ".txt" ];
                "command", `List [ `String validator; `String "{file}" ] ] ]
        |> Yojson.Basic.to_string
      in
      let responses =
        [ model_response ""
            [ "write-old", "write_file",
              `Assoc ["path", `String "edit.txt"; "content", `String "old"];
              "write-bad", "write_file",
              `Assoc ["path", `String "blocked.txt"; "content", `String "bad"];
              "edit-bad", "edit_file",
              `Assoc
                ["path", `String "edit.txt"; "oldText", `String "old";
                 "newText", `String "bad"] ];
          model_response "child done" [] ]
      in
      let _ = write_sequence_curl directory responses in
      use_fake_sandbox directory;
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
      Unix.putenv "BOILERPLATE_PROJECT_DIR" "";
      Unix.putenv "BOILERPLATE_PROJECT_READ_ONLY" "";
      let call =
        { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools", `List [`String "write_file"; `String "edit_file"]] }
      in
      let output, details =
        with_env "BOILERPLATE_VALIDATION" (Some validation_json) (fun () ->
          ok
            (Tools.execute_with_models_detailed
               ~provider_model:"local/model-name" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call))
      in
      assert (contains output.Tool.stdout "child done");
      let details =
        match details with
        | Some details -> details
        | None -> failwith "subagent result details are missing"
      in
      let child =
        match json_field "children" details with
        | Some (`List [ child ]) -> child
        | _ -> failwith "expected one subagent child"
      in
      let id =
        match json_field "id" child with
        | Some (`String id) -> id
        | _ -> failwith "subagent child id is missing"
      in
      let workspace = Store.workspace_path directory id in
      assert (read (Filename.concat workspace "edit.txt") = "old");
      assert (not (Sys.file_exists (Filename.concat workspace "blocked.txt")));
      let session = read (Store.session_path directory id) in
      assert (contains session "validation reject failed"))
  )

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
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
      let call =
        { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools", `List [`String "shell"]] }
      in
      let output, details =
        ok
          (Tools.execute_with_models_detailed
             ~provider_model:"local/model-name" ~models_path:config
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
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "1";
      let call =
        { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc
              ["tasks", `List [`String "work"];
               "tools", `List [`String "shell"]] }
      in
      expect_error "tool loop exceeded 1 model turns"
        (Tools.execute_with_models_detailed
           ~provider_model:"local/model-name" ~models_path:config
           ~session_dir:directory ~id:"parent" ~call);
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "0";
      expect_error "BOILERPLATE_SUBAGENT_MAX_TURNS must be a positive integer"
        (Tools.execute_with_models_detailed
           ~provider_model:"local/model-name" ~models_path:config
           ~session_dir:directory ~id:"parent" ~call);
      expect_error "nested subagent delegation is not allowed"
        (Subagent.execute ~tools:["subagent"] ~session_dir:directory
           ~parent_id:"parent"
           ~provider_model:"local/model-name" ~models_path:config
           ["x"]))

let run_subagent_result_write_failure_case () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          use_fake_sandbox directory;
          let marker = Filename.concat directory "sabotaged-result-path" in
          Unix.putenv "RESULT_MARKER" marker;
          let command =
            "for path in \"$TMPDIR\"/boilerplate-subagent-result*.txt; do " ^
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
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          let call =
            { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
              arguments =
                `Assoc
                  ["tasks", `List [`String "work"];
                   "tools", `List [`String "shell"]] }
          in
          let result =
            Tools.execute_with_models_detailed
              ~provider_model:"local/model-name"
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
          Unix.putenv "BOILERPLATE_TEST_SUBAGENT_RESULT_WRITE_FAILURE" "1";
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
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" prompt;
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      let output =
        ok
          (Subagent.execute ~session_dir:directory ~parent_id:"parent"
             ~provider_model:"local/model-name" ~models_path:config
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
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" missing;
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      expect_error
        ("subagent exited with status 1: " ^ missing)
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"local/model-name" ~models_path:config ["x"]);
      assert (not (Sys.file_exists invoked)))

let test_subagent_profile_selection () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = Filename.concat directory "models.json" in
          write config
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"model-name\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"high\"}}]}}}";
          Unix.putenv "BOILERPLATE_PROFILES"
            "{\"routine\":{\"provider\":\"local\",\"model\":\"model-name\",\"thinking\":\"medium\"}}";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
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
            (contains (ok (Boilerplate.Util.read_text request_log))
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
               ~provider_model:"local/model-name" ~models_path:config
               ~tasks:["bad thinking"]
           with
           | Error error -> assert (contains error "unsupported thinking level")
           | Ok _ -> failwith "unsupported subagent thinking was accepted");
          (match
             Subagent.execute_with_options ~profile:(Some "BAD!!") ~thinking:None
               ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"local/model-name" ~models_path:config
               ~tasks:["invalid profile"]
           with
           | Error error -> assert (contains error "invalid profile name")
           | Ok _ -> failwith "invalid subagent profile was accepted");
          (match
             Subagent.execute_with_options ~profile:(Some "missing") ~thinking:None
               ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"local/model-name" ~models_path:config
               ~tasks:["unknown profile"]
           with
           | Error error -> assert (contains error "unknown model profile")
           | Ok _ -> failwith "unknown subagent profile was accepted");
          let valid =
            ok
              (Subagent.execute_with_options ~profile:(Some "routine") ~thinking:None
                 ~session_dir:directory ~parent_id:"parent"
                 ~provider_model:"local/model-name" ~models_path:config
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
                       (Boilerplate.Util.read_text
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
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"model-name\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"high\"}}]}}}";
      let prompt = Filename.concat directory "combined-system.md" in
      write prompt "combined subagent system marker";
      let root = Filename.concat directory "combined-skills" in
      Unix.mkdir root 0o755;
      let demo = Filename.concat root "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      Unix.putenv "BOILERPLATE_PROFILES"
        "{\"routine\":{\"provider\":\"local\",\"model\":\"model-name\",\"thinking\":\"medium\"}}";
      Unix.putenv "BOILERPLATE_PROFILE" "";
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" prompt;
      Unix.putenv "BOILERPLATE_SKILLS" root;
      let memory_root = Filename.concat directory "combined-memory" in
      Unix.mkdir memory_root 0o755;
      write (Filename.concat memory_root "MEMORY.md") "combined memory marker";
      Unix.putenv "BOILERPLATE_MEMORY" memory_root;
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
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
        { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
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
      Unix.putenv "BOILERPLATE_PROFILE" "routine";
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
      Unix.putenv "BOILERPLATE_PROFILE" "";
      Unix.putenv "BOILERPLATE_PROFILES" "";
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let _, details =
        ok
          (Subagent.execute_detailed ~session_dir:directory ~parent_id:"parent"
             ~provider_model:"local/model-name" ~models_path:config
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
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let call =
            { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
              arguments =
                `Assoc
                  ["tasks", `List [`String "work"];
                   "tools", `List [`String "subagent"]] }
          in
          expect_error "nested subagent delegation is not allowed"
            (Tools.execute_with_models_detailed
               ~provider_model:"local/model-name" ~models_path:config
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
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          List.iter
            (fun (max_depth, depth, lineage, parent_id) ->
              Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" max_depth;
              Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" depth;
              Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" lineage;
              expect_error "subagent depth limit reached"
                (Subagent.execute ~session_dir:directory ~parent_id
                   ~provider_model:"local/model-name" ~models_path:config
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
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "1";
      Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "child,root";
      expect_error "cycle/re-entry"
        (Subagent_depth.current_context ~parent_id:"child");
      Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "child,child";
      expect_error "cycle/re-entry"
        (Subagent_depth.current_context ~parent_id:"child");
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "0";
      expect_error "BOILERPLATE_SUBAGENT_MAX_DEPTH must be a positive integer"
        (Subagent_depth.max_depth ());
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "-1";
      expect_error "BOILERPLATE_SUBAGENT_DEPTH must be a non-negative integer"
        (Subagent_depth.current_depth ());
      Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
      Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "root,,child";
      expect_error "BOILERPLATE_SUBAGENT_LINEAGE must be a comma-separated list"
        (Subagent_depth.current_lineage ()))

let test_subagent_lineage_invariant_validation () =
  Test_support.run_isolated (fun () ->
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "1";
      Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
      expect_error "lineage invariant"
        (Subagent_depth.current_context ~parent_id:"child");
      expect_error "lineage invariant"
        (Subagent_depth.child_context ~parent_id:"child" ~child_id:"grandchild"
           ~depth:1 ~lineage:[]);
      Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "root,other,child";
      expect_error "lineage invariant"
        (Subagent_depth.current_context ~parent_id:"child");
      Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
      Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "root";
      expect_error "root lineage must be empty"
        (Subagent_depth.current_context ~parent_id:"root");
      Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
      assert
        (Subagent_depth.current_context ~parent_id:"root" = Ok (0, 2, [])))

let test_subagent_nested_depth_lineage_and_metadata () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let count_dir, log = write_nested_curl directory in
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          Unix.putenv "BOILERPLATE_PROFILES" "";
          let call =
            { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
              arguments =
                `Assoc
                  ["tasks", `List [`String "root task"];
                   "tools", `List [`String "subagent"]] }
          in
          let output, details =
            ok
              (Tools.execute_with_models_detailed
                 ~provider_model:"local/model-name" ~models_path:config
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
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "2";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "root,child,grandchild";
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let call =
            { Model.argument_error = None; Model.id = "grandchild-call"; name = "subagent";
              arguments = `Assoc ["tasks", `List [`String "work"]] }
          in
          expect_error "subagent depth limit reached"
            (Tools.execute_with_models_detailed
               ~provider_model:"local/model-name" ~models_path:config
               ~session_dir:directory ~id:"grandchild" ~call);
          assert (not (Sys.file_exists marker))))

let test_subagent_child_summary_depth () =
  Test_support.run_isolated (fun () ->
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
      Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "1";
      let call =
        { Model.argument_error = None; Model.id = "child-call"; name = "subagent";
          arguments = `Assoc ["tasks", `List [`String "work"]] }
      in
      let output =
        { Tool.stdout = ""; stderr = ""; exit_code = 0; truncated = false }
      in
      assert
        (Boilerplate.Agent_loop.tool_result_summary call output
         = Some "subagent tasks=1 task=\"work\" depth=1 max_depth=2 (ok)"))

let test_subagent_custom_capability_preserves_nested_guard () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          Unix.putenv "BOILERPLATE_PROFILES" "";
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
                (fun ~store:_ ~provider_model ~models_path ~session_dir ~id ~call ->
                  ignore (provider_model, models_path, session_dir, id, call);
                  Error "custom nested guard");
              output_text = base.Agent_loop.output_text }
          in
          let output, _ =
            ok
              (Subagent.execute_detailed ~tools:["subagent"]
                 ~tool_capability:custom ~session_dir:directory ~parent_id:"parent"
                 ~provider_model:"local/model-name" ~models_path:config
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
              ("#!/bin/sh\nprintf '%s\\n' \"${BOILERPLATE_SUBAGENT_TIMEOUT:-}\" >> \"$TIMEOUT_ENV_LOG\"\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '" ^ response ^ "' > \"$out\"\n")
          in
          Unix.putenv "TIMEOUT_ENV_LOG" log;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          Unix.putenv "BOILERPLATE_PROFILES" "";
          let run ?timeout_seconds () =
            Subagent.execute_detailed_with_options ?timeout_seconds ~profile:None
              ~thinking:None ~session_dir:directory ~parent_id:"parent"
              ~provider_model:"local/model-name" ~models_path:config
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
          assert (Sys.getenv_opt "BOILERPLATE_SUBAGENT_TIMEOUT" = Some "10");
          assert_details 10 (run ());
          assert (read log = "10\n10\n");
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "0";
          assert_details 3 (run ~timeout_seconds:3 ());
          expect_error "BOILERPLATE_SUBAGENT_TIMEOUT must be a positive integer"
            (run ());
          expect_error "timeout_seconds must be a positive integer"
            (Subagent.execute ~timeout_seconds:0 ~session_dir:directory
               ~parent_id:"parent"
               ~provider_model:"local/model-name" ~models_path:config
               ["invalid"]);
          expect_error "timeout_seconds must be a positive integer"
            (Subagent.execute ~timeout_seconds:(-1) ~session_dir:directory
               ~parent_id:"parent"
               ~provider_model:"local/model-name" ~models_path:config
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
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          Fun.protect
            ~finally:(fun () -> cleanup_pid_file pid_path)
            (fun () ->
              expect_error "subagent timed out"
                (Subagent.execute ~timeout_seconds:1 ~session_dir:directory
                   ~parent_id:"parent"
                   ~provider_model:"local/model-name" ~models_path:config
                   ["slow"]);
              assert (Sys.file_exists pid_path);
              let pid = read_pid pid_path in
              assert (not (process_is_live pid));
              assert (not (Sys.file_exists survived_path));
              assert (Sys.getenv_opt "BOILERPLATE_SUBAGENT_TIMEOUT" = Some "10"))))

let test_subagent_per_call_timeout_allows_longer_than_global () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_config directory in
          let response = model_response "long enough" [] |> Yojson.Basic.to_string in
          let _ =
            write_curl directory "override-long-curl"
              ("#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nsleep 2\nprintf '%s' '" ^ response ^ "' > \"$out\"\n")
          in
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "1";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          let output =
            ok
              (Subagent.execute ~timeout_seconds:5 ~session_dir:directory
                 ~parent_id:"parent"
                 ~provider_model:"local/model-name" ~models_path:config
                 ["slow but allowed"])
          in
          assert (contains output.Tool.stdout "long enough");
          assert (Sys.getenv_opt "BOILERPLATE_SUBAGENT_TIMEOUT" = Some "1")))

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
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "2";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          Unix.putenv "BOILERPLATE_PROFILES" "";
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
                { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
                  arguments =
                    `Assoc
                      ["tasks", `List [`String "root task"];
                       "tools", `List [`String "subagent"]] }
              in
              expect_error "subagent timed out"
                (Tools.execute_with_models_detailed
                   ~provider_model:"local/model-name" ~models_path:config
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
          ("#!/bin/sh\nprintf '%s\\n' \"$BOILERPLATE_PROJECT_DIR\" \"$BOILERPLATE_PROJECT_READ_ONLY\" > \"$PROJECT_ENV_LOG\"\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '" ^ response ^ "' > \"$out\"\n")
      in
      with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "true") (fun () ->
          with_env "PROJECT_ENV_LOG" (Some log) (fun () ->
            Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
            Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "1";
            Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
            Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
            let output =
              ok
                (Subagent.execute ~session_dir:directory ~parent_id:"parent"
                   ~provider_model:"local/model-name" ~models_path:config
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

let control_call fields =
  { Model.argument_error = None; Model.id = "control-call"; name = "subagent"; arguments = `Assoc fields }

let execute_control ?(provider_model="local/model-name") directory config fields =
  match
    Tools.execute_with_models_detailed
      ~provider_model ~models_path:config
      ~session_dir:directory ~id:"parent" ~call:(control_call fields)
  with
  | Error error -> Error error
  | Ok (output, Some details) -> Ok (output, details)
  | Ok (_, None) -> Error "control details are missing"

let start_control directory config tasks extra =
  execute_control directory config
    (["action", `String "start";
      "tasks", `List (List.map (fun task -> `String task) tasks)]
     @ extra)

let status_control directory config ?id () =
  let fields =
    ["action", `String "status"]
    @ (match id with Some id -> ["id", `String id] | None -> [])
  in
  execute_control directory config fields

let child_from_details ?id details =
  match json_field "children" details with
  | Some (`List children) -> (
    match id with
    | None -> ( match children with [child] -> child | _ -> failwith "expected one child")
    | Some id ->
      (match
         List.find_opt
           (fun child -> json_field "id" child = Some (`String id))
           children
       with
       | Some child -> child
       | None -> failwith ("child not found: " ^ id)))
  | _ -> failwith "control child details are missing"

let string_json_field name json =
  match json_field name json with Some (`String value) -> value | _ -> failwith (name ^ " missing")

let rec wait_until predicate attempts =
  if predicate () then true
  else if attempts = 0 then false
  else (
    (try ignore (Unix.select [] [] [] 0.05) with Unix.Unix_error _ -> ());
    wait_until predicate (attempts - 1))

let wait_for_path path =
  if not (wait_until (fun () -> Sys.file_exists path) 200) then
    failwith ("timed out waiting for " ^ path)

let status_child directory config id =
  let _, details = ok (status_control directory config ~id ()) in
  child_from_details ~id details

let wait_for_status directory config id expected =
  let rec loop attempts =
    let child = status_child directory config id in
    if json_field "status" child = Some (`String expected) then child
    else if attempts = 0 then
      failwith
        ("timed out waiting for status " ^ expected ^ ": "
         ^ Yojson.Basic.to_string child)
    else (
      (try ignore (Unix.select [] [] [] 0.05) with Unix.Unix_error _ -> ());
      loop (attempts - 1))
  in
  loop 200

let cleanup_control_children directory =
  match status_control directory "" () with
  | Error _ -> ()
  | Ok (_, details) -> (
    match json_field "children" details with
    | Some (`List children) ->
      List.iter
        (fun child ->
          match json_field "id" child with
          | Some (`String id) ->
            ignore
              (ok
                 (execute_control directory ""
                    ["action", `String "cancel"; "id", `String id]))
          | _ -> ())
        children
    | _ -> ())

let test_subagent_start_status_and_partial_progress () =
  assert (Subagent.active_count () = 0);
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let first = Filename.concat directory "first-chunk" in
          let release = Filename.concat directory "release-chunk" in
          let _ =
            write_curl directory "stream-curl"
              "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf 'data: {\"choices\":[{\"delta\":{\"content\":\"working\"}}]}\\n\\n' > \"$out\"\n: > \"$CURL_FIRST_CHUNK\"\nwhile [ ! -f \"$CURL_RELEASE\" ]; do sleep 0.05; done\nprintf 'data: [DONE]\\n\\n' >> \"$out\"\n"
          in
          Unix.putenv "CURL_FIRST_CHUNK" first;
          Unix.putenv "CURL_RELEASE" release;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let started_at = Unix.gettimeofday () in
          let output, details =
            ok (start_control directory config ["work"] [])
          in
          assert (Subagent.active_count () = 1);
          assert (Unix.gettimeofday () -. started_at < 1.0);
          assert (contains output.Tool.stdout "status=running");
          let child = child_from_details details in
          let id = string_json_field "id" child in
          assert (json_field "sessionId" child = Some (`String id));
          assert (json_field "status" child = Some (`String "running"));
          wait_for_path first;
          let rec wait_for_text attempts =
            let current = status_child directory config id in
            match json_field "lastText" current with
            | Some (`String text) when contains text "working" -> current
            | _ when attempts = 0 -> failwith "partial text was not exposed"
            | _ ->
              (try ignore (Unix.select [] [] [] 0.05) with Unix.Unix_error _ -> ());
              wait_for_text (attempts - 1)
          in
          let partial = wait_for_text 40 in
          let active =
            ok
              (Subagent.active_status ~session_dir:directory ~parent_id:"parent" ())
          in
          assert (List.length active = 1);
          let current = List.hd active in
          assert (json_field "id" current = Some (`String id));
          assert (json_field "status" current = Some (`String "running"));
          (match json_field "lastText" current with
           | Some (`String text) -> assert (contains text "working")
           | _ -> failwith "active status lost partial text");
          assert (json_field "status" partial = Some (`String "running"));
          (match Boilerplate.Util.write_text release "go" with
           | Ok () -> ()
           | Error error -> failwith error);
          let completed = wait_for_status directory config id "completed" in
          assert (Subagent.active_count () = 0);
          (match json_field "resultPreview" completed with
           | Some (`String preview) -> assert (contains preview "working")
           | _ -> failwith "completed result preview is missing"));
          assert (
            Sys.readdir directory
            |> Array.to_list
            |> List.for_all (fun name ->
                   not (String.starts_with ~prefix:".subagent-control" name))))

let test_subagent_steer_reaches_running_child () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () ->
          cleanup_control_children directory;
          let release = Filename.concat directory "release-shell" in
          if Sys.file_exists release then Sys.remove release)
        (fun () ->
          let config = write_config directory in
          let marker = Filename.concat directory "shell-started" in
          let release = Filename.concat directory "release-shell" in
          let responses =
            [ model_response ""
                [ "shell-call", "shell",
                  `Assoc
                    ["command",
                     `String
                       "printf started > \"$STEER_SHELL_MARKER\"; while [ ! -f \"$STEER_RELEASE\" ]; do sleep 0.05; done"] ];
              model_response "steered reply" [] ]
          in
          let sequence_dir = write_sequence_curl directory responses in
          use_fake_sandbox directory;
          Unix.putenv "STEER_SHELL_MARKER" marker;
          Unix.putenv "STEER_RELEASE" release;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details = ok (start_control directory config ["work"] ["tools", `List [`String "shell"]]) in
          let child = child_from_details details in
          let id = string_json_field "id" child in
          wait_for_path marker;
          let _, steer_details =
            ok
              (execute_control directory config
                 ["action", `String "steer"; "id", `String id;
                  "message", `String "please continue"])
          in
          assert (json_field "steerQueued" steer_details = Some (`Int 1));
          assert (json_field "steerSequence" steer_details = Some (`Int 0));
          let _, second_details =
            ok
              (execute_control directory config
                 ["action", `String "steer"; "id", `String id;
                  "message", `String "second"])
          in
          assert (json_field "steerQueued" second_details = Some (`Int 2));
          assert (json_field "steerSequence" second_details = Some (`Int 1));
          for _ = 1 to 30 do
            ignore
              (ok
                 (execute_control directory config
                    ["action", `String "steer"; "id", `String id;
                     "message", `String "queued"]))
          done;
          expect_error "subagent steering queue is full"
            (execute_control directory config
               ["action", `String "steer"; "id", `String id;
                "message", `String "overflow"]);
          write release "go";
          let _ = wait_for_status directory config id "completed" in
          let request =
            read (Filename.concat sequence_dir "request-2.json")
          in
          assert (contains request "Parent steering: please continue");
          assert (contains request "\"role\":\"user\"");
          expect_error "subagent child is not running"
            (execute_control directory config
               ["action", `String "steer"; "id", `String id;
                "message", `String "too late"])))

let test_subagent_cancel_only_target_child () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () ->
          cleanup_control_children directory;
          List.iter
            (fun name ->
              let path = Filename.concat directory name in
              if Sys.file_exists path then Sys.remove path)
            ["release-target"; "release-sibling"])
        (fun () ->
          let config = write_config directory in
          let pid_dir = Filename.concat directory "cancel-pids" in
          let release_dir = Filename.concat directory "cancel-release" in
          Unix.mkdir pid_dir 0o755;
          Unix.mkdir release_dir 0o755;
          let _ =
            write_curl directory "cancel-curl"
              "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ntask=sibling\nif grep -q 'target-task' \"$request\"; then task=target; fi\nprintf '%s' \"$$\" > \"$CANCEL_PID_DIR/$task.pid\"\nsleep 30 &\nchild=$!\nprintf '%s' \"$child\" > \"$CANCEL_PID_DIR/$task.child.pid\"\nwhile [ ! -f \"$CANCEL_RELEASE_DIR/$task\" ]; do sleep 0.05; done\nkill \"$child\" 2>/dev/null || true\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"'\"$task\"' done\"}}]}' > \"$out\"\n"
          in
          Unix.putenv "CANCEL_PID_DIR" pid_dir;
          Unix.putenv "CANCEL_RELEASE_DIR" release_dir;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "15";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details =
            ok
              (start_control directory config ["target-task"; "sibling-task"]
                 [])
          in
          let children =
            match json_field "children" details with
            | Some (`List children) -> children
            | _ -> failwith "cancel children are missing"
          in
          assert (List.length children = 2);
          let target = List.nth children 0 in
          let sibling = List.nth children 1 in
          let target_id = string_json_field "id" target in
          let sibling_id = string_json_field "id" sibling in
          wait_for_path (Filename.concat pid_dir "target.pid");
          wait_for_path (Filename.concat pid_dir "sibling.pid");
          wait_for_path (Filename.concat pid_dir "target.child.pid");
          wait_for_path (Filename.concat pid_dir "sibling.child.pid");
          let _, cancelled_details =
            ok
              (execute_control directory config
                 ["action", `String "cancel"; "id", `String target_id])
          in
          let cancelled = child_from_details ~id:target_id cancelled_details in
          assert (json_field "status" cancelled = Some (`String "cancelled"));
          assert (json_field "alreadyFinished" cancelled_details = Some (`Bool false));
          let target_pid = read_pid (Filename.concat pid_dir "target.pid") in
          let target_child_pid =
            read_pid (Filename.concat pid_dir "target.child.pid")
          in
          assert (not (process_is_live target_pid));
          assert (not (process_is_live target_child_pid));
          assert (json_field "status" (status_child directory config sibling_id)
                  = Some (`String "running"));
          write (Filename.concat release_dir "sibling") "go";
          let _ = wait_for_status directory config sibling_id "completed" in
          assert (json_field "status" (status_child directory config target_id)
                  = Some (`String "cancelled"))))

let test_subagent_background_timeout () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let pid_path = Filename.concat directory "background-timeout.pid" in
          let _ =
            write_curl directory "background-slow-curl"
              "#!/bin/sh\nprintf '%s' \"$$\" > \"$BACKGROUND_TIMEOUT_PID\"\nsleep 5\n"
          in
          Unix.putenv "BACKGROUND_TIMEOUT_PID" pid_path;
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details =
            ok (start_control directory config ["slow"] ["timeout_seconds", `Int 1])
          in
          let child = child_from_details details in
          let id = string_json_field "id" child in
          wait_for_path pid_path;
          let timed_out = wait_for_status directory config id "timed_out" in
          (match json_field "error" timed_out with
           | Some (`String error) ->
             assert (contains error "subagent timed out");
             assert (contains error ("Use subagent status id=" ^ id));
             assert (contains error ("action \"resume\" id=" ^ id))
           | _ -> failwith "timeout error is missing");
          assert (not (process_is_live (read_pid pid_path)))))

let test_subagent_resume_after_timeout () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let marker = Filename.concat directory "resume-shell-started" in
          let responses =
            [ model_response ""
                [ "slow-call", "shell",
                  `Assoc
                    ["command",
                     `String
                       "printf started > \"$RESUME_SHELL_MARKER\"; sleep 5"] ];
              model_response "resumed reply" [] ]
          in
          let sequence_dir = write_sequence_curl directory responses in
          use_fake_sandbox directory;
          Unix.putenv "RESUME_SHELL_MARKER" marker;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details =
            ok
              (start_control directory config ["original task"]
                 ["tools", `List [`String "shell"];
                  "timeout_seconds", `Int 1])
          in
          let source_id = string_json_field "id" (child_from_details details) in
          wait_for_path marker;
          let _ = wait_for_status directory config source_id "timed_out" in
          let source_path = Store.session_path directory source_id in
          let source_before = read source_path in
          let source = ok (Store.read ~session_dir:directory ~id:source_id) in
          assert (source.Session.entries <> []);
          let output, resumed_details =
            ok
              (execute_control directory config
                 ["action", `String "run";
                  "tasks", `List [`String "continue"];
                  "resume_from", `String source_id;
                  "tools", `List [`String "shell"];
                  "timeout_seconds", `Int 5])
          in
          assert (contains output.Tool.stdout "resumed reply");
          let resumed_id =
            string_json_field "id" (child_from_details resumed_details)
          in
          assert (resumed_id <> source_id);
          let resumed_session =
            read (Store.session_path directory resumed_id)
          in
          assert (contains resumed_session "original task");
          assert (contains resumed_session "slow-call");
          assert
            (contains resumed_session
               "ended before this tool call completed");
          assert (contains resumed_session "resumed reply");
          assert (read source_path = source_before);
          let request =
            read (Filename.concat sequence_dir "request-2.json")
          in
          assert (contains request "original task");
          assert (contains request "slow-call");
          assert (contains request "ended before this tool call completed");
          assert (contains request "continue")))

let test_subagent_resume_action_after_timeout () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let marker = Filename.concat directory "resume-action-shell-started" in
          let responses =
            [ model_response ""
                [ "slow-call", "shell",
                  `Assoc
                    ["command",
                     `String
                       "printf started > \"$RESUME_ACTION_SHELL_MARKER\"; sleep 5"] ];
              model_response "resumed reply" [] ]
          in
          let sequence_dir = write_sequence_curl directory responses in
          use_fake_sandbox directory;
          Unix.putenv "RESUME_ACTION_SHELL_MARKER" marker;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details =
            ok
              (start_control directory config ["original task"]
                 ["tools", `List [`String "shell"];
                  "timeout_seconds", `Int 1])
          in
          let source_id = string_json_field "id" (child_from_details details) in
          wait_for_path marker;
          let _ = wait_for_status directory config source_id "timed_out" in
          let read_output, _ =
            ok
              (execute_control directory config
                 ["action", `String "read"; "id", `String source_id])
          in
          assert (contains read_output.Tool.stdout "original task");
          let _, resumed_details =
            ok
              (execute_control directory config
                 ["action", `String "resume"; "id", `String source_id;
                  "tasks", `List [`String "continue"];
                  "tools", `List [`String "shell"];
                  "timeout_seconds", `Int 5])
          in
          assert (json_field "action" resumed_details = Some (`String "resume"));
          let resumed_id =
            string_json_field "id" (child_from_details resumed_details)
          in
          assert (resumed_id <> source_id);
          let _ = wait_for_status directory config resumed_id "completed" in
          let request =
            read (Filename.concat sequence_dir "request-2.json")
          in
          assert (contains request "original task");
          assert (contains request "continue")))

let test_subagent_start_validates_resume_source_before_spawn () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          expect_error "invalid resume session id"
            (start_control directory config ["invalid"]
               ["resume_from", `String "bad/id"]);
          let sessions =
            Sys.readdir directory |> Array.to_list
            |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
          in
          assert (sessions = ["parent.jsonl"])))

let test_subagent_run_validates_resume_source_before_spawn () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          expect_error "invalid resume session id"
            (execute_control directory config
               ["action", `String "run";
                "tasks", `List [`String "invalid"];
                "resume_from", `String "bad/id"]);
          let sessions =
            Sys.readdir directory |> Array.to_list
            |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
          in
          assert (sessions = ["parent.jsonl"])))

let test_subagent_active_resume_source_after_todo () =
  with_temp_dir (fun directory ->
      let release = Filename.concat directory "todo-child-release" in
      Fun.protect
        ~finally:(fun () ->
          if not (Sys.file_exists release) then write release "go";
          cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let marker = Filename.concat directory "todo-child-shell-started" in
          let responses =
            [ model_response ""
                [ "todo-call", "todo",
                  `Assoc ["action", `String "add"; "text", `String "track task"] ];
              model_response ""
                [ "shell-call", "shell",
                  `Assoc
                    ["command",
                     `String
                       "printf started > \"$TODO_CHILD_MARKER\"; while [ ! -f \"$TODO_CHILD_RELEASE\" ]; do sleep 0.05; done"] ];
              model_response "child done" [] ]
          in
          let _ = write_sequence_curl directory responses in
          use_fake_sandbox directory;
          Unix.putenv "TODO_CHILD_MARKER" marker;
          Unix.putenv "TODO_CHILD_RELEASE" release;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details =
            ok
              (start_control directory config ["work"]
                 ["tools", `List [`String "todo"; `String "shell"]])
          in
          let source_id = string_json_field "id" (child_from_details details) in
          wait_for_path marker;
          expect_error "is active"
            (start_control directory config ["resumed"]
               ["resume_from", `String source_id; "tools", `List [`String "todo"]]);
          write release "go";
          let _ = wait_for_status directory config source_id "completed" in
          let source = ok (Store.read ~session_dir:directory ~id:source_id) in
          assert
            (List.exists (fun entry -> entry.Session.kind = "todo")
               source.Session.entries)))

let test_subagent_start_rejects_active_resume_source () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _ =
            ok
              (Store.create_subagent ~session_dir:directory ~id:"source"
                 ~cwd:"/tmp" ~parent_id:"parent" ~depth:1)
          in
          let ready = Filename.concat directory "source-lock-ready" in
          let release = Filename.concat directory "source-lock-release" in
          let pid = Unix.fork () in
          if pid = 0 then (
            Store.reset_locks_after_fork ();
            match
              Store.with_run_lock ~session_dir:directory ~id:"source" (fun () ->
                write ready "ready";
                while not (Sys.file_exists release) do
                  Unix.sleep 1
                done;
                Ok ())
            with
            | Ok () -> Unix._exit 0
            | Error error ->
              write (Filename.concat directory "source-lock-error") error;
              Unix._exit 1)
          else
            Fun.protect
              ~finally:(fun () ->
                if not (Sys.file_exists release) then write release "go";
                ignore (Unix.waitpid [] pid))
              (fun () ->
                wait_for_path ready;
                expect_error "is active"
                  (start_control directory config ["invalid"]
                     ["resume_from", `String "source"]);
                let sessions =
                  Sys.readdir directory |> Array.to_list
                  |> List.filter (fun name -> Filename.check_suffix name ".jsonl")
                  |> List.sort String.compare
                in
                assert (sessions = ["parent.jsonl"; "source.jsonl"]))))

let test_subagent_parent_cancel_cleans_background () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () ->
          Boilerplate.Cancel.reset_cancel ();
          cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let pid_path = Filename.concat directory "parent-cancel.pid" in
          let _ =
            write_curl directory "parent-cancel-curl"
              "#!/bin/sh\nprintf '%s' \"$$\" > \"$PARENT_CANCEL_PID\"\nsleep 30\n"
          in
          Unix.putenv "PARENT_CANCEL_PID" pid_path;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "15";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details = ok (start_control directory config ["slow"] []) in
          let child = child_from_details details in
          let id = string_json_field "id" child in
          wait_for_path pid_path;
          Boilerplate.Cancel.request_cancel ();
          let _ = wait_for_status directory config id "cancelled" in
          assert (not (process_is_live (read_pid pid_path)))))

let test_subagent_background_failure () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let _ =
            write_curl directory "background-failing-curl"
              "#!/bin/sh\nprintf 'simulated background failure\\n' >&2\nexit 22\n"
          in
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details = ok (start_control directory config ["fail"] []) in
          let child = child_from_details details in
          let id = string_json_field "id" child in
          let failed = wait_for_status directory config id "failed" in
          match json_field "error" failed with
          | Some (`String error) ->
            assert (contains error "simulated background failure")
          | _ -> failwith "background failure error is missing"))

let test_subagent_exit_cleans_background_child () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let pid_path = Filename.concat directory "exit-curl.pid" in
          let _ =
            write_curl directory "exit-slow-curl"
              "#!/bin/sh\nprintf '%s' \"$$\" > \"$EXIT_CURL_PID\"\nsleep 30\n"
          in
          Unix.putenv "EXIT_CURL_PID" pid_path;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "15";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let pid = Unix.fork () in
          if pid = 0 then (
            try
              let _, details = ok (start_control directory config ["slow"] []) in
              ignore (child_from_details details);
              wait_for_path pid_path;
              exit 0
            with exn ->
              Printf.eprintf "exit cleanup child failed: %s\n"
                (Printexc.to_string exn);
              exit 1)
          else if pid < 0 then failwith "could not fork exit cleanup test"
          else
            let _, status = Unix.waitpid [] pid in
            assert (status = Unix.WEXITED 0);
            wait_for_path pid_path;
            assert (not (process_is_live (read_pid pid_path)))))

let test_subagent_history_is_bounded () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let _ =
            write_curl directory "history-curl"
              "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"done\"}}]}' > \"$out\"\n"
          in
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          List.iter
            (fun _ ->
              let _, details = ok (start_control directory config ["work"] []) in
              let child = child_from_details details in
              let id = string_json_field "id" child in
              ignore (wait_for_status directory config id "completed"))
            (List.init 17 (fun _ -> ()));
          let _, details = ok (status_control directory "" ()) in
          match json_field "children" details with
          | Some (`List children) -> assert (List.length children = 16)
          | _ -> failwith "bounded history details are missing"))

let test_subagent_read_and_wait_completed_child () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let _ = write_sequence_curl directory [model_response "readable reply" []] in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details = ok (start_control directory config ["work"] []) in
          let id = string_json_field "id" (child_from_details details) in
          let _, wait_details =
            ok
              (execute_control directory config
                 ["action", `String "wait"; "id", `String id;
                  "timeout_seconds", `Int 10])
          in
          let waited = child_from_details ~id wait_details in
          assert (json_field "status" waited = Some (`String "completed"));
          assert (json_field "waitedTimedOut" wait_details = Some (`Bool false));
          let output, _ =
            ok
              (execute_control directory config
                 ["action", `String "read"; "id", `String id; "tail", `Bool true])
          in
          assert (contains output.Tool.stdout "readable reply")))

let test_subagent_wait_unknown_and_timeout_expiry () =
  expect_error "unknown subagent child"
    (execute_control "/tmp" ""
       ["action", `String "wait"; "id", `String "missing"; "timeout_seconds", `Int 60]);
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let pid_path = Filename.concat directory "wait-timeout.pid" in
          let _ =
            write_curl directory "wait-slow-curl"
              ("#!/bin/sh\nprintf '%s' \"$$\" > \"$WAIT_TIMEOUT_PID\"\nsleep 5\n")
          in
          Unix.putenv "WAIT_TIMEOUT_PID" pid_path;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details = ok (start_control directory config ["slow"] []) in
          let id = string_json_field "id" (child_from_details details) in
          wait_for_path pid_path;
          let _, wait_details =
            ok
              (execute_control directory config
                 ["action", `String "wait"; "id", `String id;
                  "timeout_seconds", `Int 1])
          in
          assert (json_field "waitedTimedOut" wait_details = Some (`Bool true));
          assert (json_field "status" (child_from_details ~id wait_details)
                  = Some (`String "running"))))

let test_subagent_read_untracked_session_fallback () =
  with_temp_dir (fun directory ->
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let _ =
        ok
          (Store.create_subagent ~session_dir:directory ~id:"child-1" ~cwd:"/tmp"
             ~parent_id:"parent" ~depth:1)
      in
      let store = Store.jsonl ~session_dir:directory in
      ignore (ok (store.append_message ~id:"child-1" ~role:"assistant" ~text:"fallback reply"));
      let output, _ =
        ok
          (execute_control directory ""
             ["action", `String "read"; "id", `String "child-1"; "tail", `Bool true])
      in
      assert (contains output.Tool.stdout "fallback reply");
      let _ =
        ok
          (Store.create_subagent ~session_dir:directory ~id:"child-2" ~cwd:"/tmp"
             ~parent_id:"other" ~depth:1)
      in
      expect_error "unknown subagent child"
        (execute_control directory ""
           ["action", `String "read"; "id", `String "child-2"]))

let test_subagent_roles_lists_configured_roles () =
  let previous = Sys.getenv_opt "BOILERPLATE_SUBAGENTS" in
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv "BOILERPLATE_SUBAGENTS" value
      | None -> Unix.putenv "BOILERPLATE_SUBAGENTS" "")
    (fun () ->
      Unix.putenv "BOILERPLATE_SUBAGENTS"
        "{\"scout\":{\"profile\":\"light\",\"thinking\":\"high\",\"tools\":[\"read_file\"]},\"bare\":{\"tools\":[]},\"prompted\":{\"system_prompt_file\":\"/tmp/prompt.md\"}}";
      let output, details =
        ok (execute_control "/tmp" "" ["action", `String "roles"])
      in
      assert (contains output.Tool.stdout "scout profile=light thinking=high tools=read_file prompt=absent");
      assert (contains output.Tool.stdout "bare profile=unset thinking=unset tools=none prompt=absent");
      assert (contains output.Tool.stdout "prompted profile=unset thinking=unset tools=unset prompt=present");
      match json_field "roles" details with
      | Some (`List roles) -> assert (List.length roles = 3)
      | _ -> failwith "roles details are missing")

let test_subagent_cancel_records_reason () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let pid_path = Filename.concat directory "cancel-reason.pid" in
          let _ =
            write_curl directory "cancel-reason-curl"
              ("#!/bin/sh\nprintf '%s' \"$$\" > \"$CANCEL_REASON_PID\"\nsleep 30\n")
          in
          Unix.putenv "CANCEL_REASON_PID" pid_path;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "15";
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let _, details = ok (start_control directory config ["slow"] []) in
          let id = string_json_field "id" (child_from_details details) in
          wait_for_path pid_path;
          let _, cancelled_details =
            ok
              (execute_control directory config
                 ["action", `String "cancel"; "id", `String id;
                  "reason", `String "operator stop"])
          in
          let cancelled = child_from_details ~id cancelled_details in
          assert (json_field "status" cancelled = Some (`String "cancelled"));
          assert (json_field "cancelReason" cancelled = Some (`String "operator stop"));
          let _, again_details =
            ok
              (execute_control directory config
                 ["action", `String "cancel"; "id", `String id;
                  "reason", `String "too late"])
          in
          assert (json_field "alreadyFinished" again_details = Some (`Bool true));
          assert
            (json_field "cancelReason" (child_from_details ~id again_details)
             = Some (`String "operator stop"));
          expect_error "exceeds 256 bytes"
            (execute_control directory config
               ["action", `String "cancel"; "id", `String id;
                "reason", `String (String.make 257 'x')])))

let test_subagent_control_validation_and_schema () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let marker = Filename.concat directory "must-not-spawn" in
      let _ = write_curl directory "validation-curl" ("#!/bin/sh\n: > " ^ marker ^ "\n") in
      expect_error "at most 4 tasks"
        (start_control directory config ["1"; "2"; "3"; "4"; "5"] []);
      assert (not (Sys.file_exists marker));
      expect_error "unknown subagent child"
        (status_control directory "" ~id:"missing" ());
      expect_error "message must be a string"
        (execute_control directory "" ["action", `String "steer"; "id", `String "missing"]);
      expect_error "message must be non-empty"
        (execute_control directory ""
           ["action", `String "steer"; "id", `String "missing";
            "message", `String ""]);
      expect_error "unknown subagent child"
        (execute_control directory "" ["action", `String "cancel"; "id", `String "missing"]);
      let properties =
        match json_field "function" Tools.subagent_schema with
        | Some function_json -> (
          match json_field "parameters" function_json with
          | Some parameters -> (
            match json_field "properties" parameters with
            | Some (`Assoc fields) -> fields
            | _ -> failwith "subagent properties missing")
          | _ -> failwith "subagent parameters missing")
        | _ -> failwith "subagent function missing"
      in
      (match List.assoc_opt "action" properties with
       | Some (`Assoc fields) -> (
         match List.assoc_opt "enum" fields with
         | Some (`List values) ->
           assert
             (List.for_all
                (fun action -> List.mem (`String action) values)
                ["run"; "start"; "resume"; "status"; "steer"; "cancel"; "read"; "wait";
                 "roles"]);
           assert (List.mem_assoc "entry_id" properties);
           assert (List.mem_assoc "offset" properties);
           assert (List.mem_assoc "limit" properties);
           assert (List.mem_assoc "tail" properties);
           assert (List.mem_assoc "reason" properties);
           (match json_field "function" Tools.session_read_schema with
           | Some function_json -> (
             match json_field "parameters" function_json with
             | Some parameters -> (
               match json_field "properties" parameters with
               | Some (`Assoc read_properties) ->
                 assert (List.mem_assoc "tail" read_properties)
               | _ -> failwith "session_read properties missing")
             | _ -> failwith "session_read parameters missing")
           | _ -> failwith "session_read function missing")
         | _ -> failwith "action enum missing")
       | _ -> failwith "action schema missing");
      assert (List.mem_assoc "id" properties);
      assert (List.mem_assoc "message" properties);
      assert (List.mem_assoc "agent" properties);
      assert (List.mem_assoc "resume_from" properties);
      expect_error "id must be a string"
        (execute_control directory config
           ["action", `String "resume";
            "tasks", `List [`String "continue"]]);
      expect_error "use id for resume"
        (execute_control directory config
           ["action", `String "resume"; "id", `String "child";
            "resume_from", `String "child";
            "tasks", `List [`String "continue"]]);
      expect_error "subagent resume accepts at most 4 tasks"
        (execute_control directory config
           ["action", `String "resume"; "id", `String "child";
            "tasks",
            `List
              [ `String "one"; `String "two"; `String "three"; `String "four";
                `String "five" ]]);
      expect_error "only valid for run and start"
        (execute_control directory config
           ["action", `String "status"; "agent", `String "reviewer"]);
      expect_error "only valid for run and start"
        (execute_control directory config
           ["action", `String "status"; "resume_from", `String "child"]);
      let summary_call =
        control_call
          ["action", `String "status"; "id", `String "child"]
      in
      let output =
        { Tool.stdout = "id=child status=running"; stderr = "";
          exit_code = 0; truncated = false }
      in
      assert
        (Agent_loop.tool_result_summary summary_call output
         = Some "subagent action=\"status\" id=\"child\" status=running (ok)"))

let write_role_model_config directory =
  let config = Filename.concat directory "role-models.json" in
  write config
    "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"model-name\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"low\":\"low\",\"medium\":\"high\"}}]}}}";
  config

let require_details = function
  | Some details -> details
  | None -> failwith "subagent result details are missing"

let child_details details =
  match json_field "children" details with
  | Some (`List [child]) -> child
  | _ -> failwith "expected one subagent child"

let request_tool_names request =
  match json_field "tools" request with
  | Some (`List tools) -> schema_names tools
  | _ -> []

let system_prompt_text request =
  match json_field "messages" request with
  | Some (`List messages) ->
    let rec find = function
      | [] -> failwith "system prompt message is missing"
      | message :: rest ->
        if json_field "role" message = Some (`String "system") then
          match json_field "content" message with
          | Some (`String content) -> content
          | _ -> failwith "system prompt content is not a string"
        else find rest
    in
    find messages
  | _ -> failwith "model request messages are missing"

let role_environment role_prompt =
  `Assoc
    ["reviewer",
     `Assoc
       ["profile", `String "routine"; "thinking", `String "medium";
        "tools", `List [`String "read_file"];
        "system_prompt_file", `String role_prompt]]
  |> Yojson.Basic.to_string

let role_profiles =
  "{\"routine\":{\"provider\":\"local\",\"model\":\"model-name\",\"thinking\":\"low\"},\"other\":{\"provider\":\"local\",\"model\":\"model-name\",\"thinking\":\"medium\"}}"

let test_subagent_named_role_defaults () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        let config = write_role_model_config directory in
        let base_prompt = Filename.concat directory "base.md" in
        let role_prompt = Filename.concat directory "role.md" in
        write base_prompt "base harness marker";
        write role_prompt "---\nname: raw markdown\n---\nROLE_PROMPT_MARKER\n";
        Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
        Unix.putenv "BOILERPLATE_SUBAGENTS" (role_environment role_prompt);
        Unix.putenv "BOILERPLATE_PROFILE" "";
        Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" base_prompt;
        Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
        Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
        let sequence_dir =
          write_sequence_curl directory [model_response "role child" []]
        in
        use_fake_sandbox directory;
        let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
        let call =
          control_call
            ["agent", `String "reviewer";
             "tasks", `List [`String "work"]]
        in
        let output, details =
          ok
            (Tools.execute_with_models_detailed ~provider_model:"" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call)
        in
        let details = require_details details in
        assert (json_field "agent" details = Some (`String "reviewer"));
        let child = child_details details in
        assert (json_field "agent" child = Some (`String "reviewer"));
        assert (json_field "profile" child = Some (`String "routine"));
        assert (json_field "thinking" child = Some (`String "medium"));
        assert (json_field "capabilities" child =
                  Some (`List [`String "read_file"]));
        let request =
          Yojson.Basic.from_string
            (read (Filename.concat sequence_dir "request-1.json"))
        in
        let system_prompt = system_prompt_text request in
        let base_index = substring_index system_prompt "base harness marker" in
        let separator = "\n\n## Subagent role: reviewer\n\n" in
        let separator_index = substring_index system_prompt separator in
        let role_index = substring_index system_prompt "ROLE_PROMPT_MARKER" in
        (match base_index, separator_index, role_index with
         | Some base, Some separator, Some role ->
           assert (base < separator && separator < role)
         | _ -> failwith "role prompt separator or ordering is missing");
        assert (contains system_prompt "name: raw markdown");
        assert (request_tool_names request = ["read_file"]);
        let summary = Agent_loop.tool_result_summary call output in
        assert (summary <> None);
        assert (contains (Option.get summary) "agent=reviewer");
        let child_id = string_json_field "id" child in
        let session = read (Store.session_path directory child_id) in
        assert (contains session "\"type\":\"usage\"");
        assert (contains session "\"profile\":\"routine\"");
        assert (contains session "\"thinking\":\"medium\"")))

let test_subagent_role_explicit_overrides () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        let config = write_role_model_config directory in
        let role_prompt = Filename.concat directory "role.md" in
        write role_prompt "role override marker";
        Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
        Unix.putenv "BOILERPLATE_SUBAGENTS" (role_environment role_prompt);
        Unix.putenv "BOILERPLATE_PROFILE" "";
        Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
        Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
        let sequence_dir =
          write_sequence_curl directory [model_response "override child" []]
        in
        use_fake_sandbox directory;
        let call =
          control_call
            ["agent", `String "reviewer"; "tools", `List [`String "shell"];
             "profile", `String "other"; "thinking", `String "low";
             "tasks", `List [`String "work"]]
        in
        let _, details =
          ok
            (Tools.execute_with_models_detailed ~provider_model:"" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call)
        in
        let child = child_details (require_details details) in
        assert (json_field "profile" child = Some (`String "other"));
        assert (json_field "thinking" child = Some (`String "low"));
        assert (json_field "capabilities" child = Some (`List [`String "shell"]));
        let request =
          Yojson.Basic.from_string
            (read (Filename.concat sequence_dir "request-1.json"))
        in
        assert (request_tool_names request = ["shell"]);
        let child_id = string_json_field "id" child in
        let session = read (Store.session_path directory child_id) in
        assert (contains session "\"profile\":\"other\"");
        assert (contains session "\"thinking\":\"low\"")))

let test_subagent_role_empty_tools_override () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        let config = write_role_model_config directory in
        let role_prompt = Filename.concat directory "role.md" in
        write role_prompt "empty tools role marker";
        Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
        Unix.putenv "BOILERPLATE_SUBAGENTS" (role_environment role_prompt);
        Unix.putenv "BOILERPLATE_PROFILE" "";
        Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
        let sequence_dir =
          write_sequence_curl directory [model_response "no tools child" []]
        in
        let call =
          control_call
            ["agent", `String "reviewer"; "tools", `List [];
             "profile", `String "other"; "thinking", `String "low";
             "tasks", `List [`String "work"]]
        in
        let _, details =
          ok
            (Tools.execute_with_models_detailed ~provider_model:"" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call)
        in
        let details = require_details details in
        assert (json_field "allowed_tools" details = Some (`List []));
        let child = child_details details in
        assert (json_field "capabilities" child = Some (`List []));
        assert (json_field "profile" child = Some (`String "other"));
        assert (json_field "thinking" child = Some (`String "low"));
        let request =
          Yojson.Basic.from_string
            (read (Filename.concat sequence_dir "request-1.json"))
        in
        assert (json_field "tools" request = None);
        let child_id = string_json_field "id" child in
        let session = read (Store.session_path directory child_id) in
        assert (contains session "\"profile\":\"other\"");
        assert (contains session "\"thinking\":\"low\"")))

let test_subagent_default_tools_execute () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let responses =
        [ model_response ""
            [ "write-call", "write_file",
              `Assoc ["path", `String "default.txt";
                      "content", `String "default-tool"] ];
          model_response "child done" [] ]
      in
      let sequence_dir = write_sequence_curl directory responses in
      use_fake_sandbox directory;
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
      let call =
        { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc ["tasks", `List [`String "use a tool"]] }
      in
      let output, details =
        ok
          (Tools.execute_with_models_detailed
             ~provider_model:"local/model-name" ~models_path:config
             ~session_dir:directory ~id:"parent" ~call)
      in
      assert (output.Tool.stdout = "[Task 1]\nchild done");
      let details = require_details details in
      let child = child_details details in
      let expected = default_subagent_tool_names () in
      assert (json_field "capabilities" child =
              Some (`List (List.map (fun name -> `String name) expected)));
      let child_id = string_json_field "id" child in
      let workspace = Store.workspace_path directory child_id in
      assert (read (Filename.concat workspace "default.txt") = "default-tool");
      let request =
        Yojson.Basic.from_string
          (read (Filename.concat sequence_dir "request-1.json"))
      in
      assert (request_tool_names request = expected);
      assert (List.mem "write_file" expected);
      assert (not (List.mem "subagent" expected)))

let test_subagent_no_role_empty_tools () =
  with_temp_dir (fun directory ->
      let config = write_config directory in
      let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
      let sequence_dir =
        write_sequence_curl directory [model_response "no tools child" []]
      in
      Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
      let call =
        { Model.argument_error = None; Model.id = "parent-call"; name = "subagent";
          arguments =
            `Assoc ["tasks", `List [`String "reply"];
                    "tools", `List []] }
      in
      let output, details =
        ok
          (Tools.execute_with_models_detailed
             ~provider_model:"local/model-name" ~models_path:config
             ~session_dir:directory ~id:"parent" ~call)
      in
      assert (output.Tool.stdout = "[Task 1]\nno tools child");
      let details = require_details details in
      assert (json_field "allowed_tools" details = Some (`List []));
      let child = child_details details in
      assert (json_field "capabilities" child = Some (`List []));
      let request =
        Yojson.Basic.from_string
          (read (Filename.concat sequence_dir "request-1.json"))
      in
      assert (json_field "tools" request = None))

let test_subagent_start_default_tools () =
  with_temp_dir (fun directory ->
      Fun.protect
        ~finally:(fun () -> cleanup_control_children directory)
        (fun () ->
          let config = write_config directory in
          let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
          let sequence_dir =
            write_sequence_curl directory [model_response "started child" []]
          in
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
          let _, details =
            ok (start_control directory config ["background task"] [])
          in
          let child = child_details details in
          let id = string_json_field "id" child in
          let completed = wait_for_status directory config id "completed" in
          assert (json_field "status" completed = Some (`String "completed"));
          let expected = default_subagent_tool_names () in
          let request =
            Yojson.Basic.from_string
              (read (Filename.concat sequence_dir "request-1.json"))
          in
          assert (request_tool_names request = expected);
          assert (not (List.mem "subagent" expected))))

let test_subagent_role_partial_inheritance () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        let config = write_role_model_config directory in
        let role_prompt = Filename.concat directory "role.md" in
        write role_prompt "partial inheritance marker";
        Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
        Unix.putenv "BOILERPLATE_SUBAGENTS" (role_environment role_prompt);
        Unix.putenv "BOILERPLATE_PROFILE" "";
        Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
        Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
        let sequence_dir =
          write_sequence_curl directory [model_response "partial child" []]
        in
        use_fake_sandbox directory;
        let call =
          control_call
            ["agent", `String "reviewer"; "profile", `String "other";
             "tasks", `List [`String "work"]]
        in
        let _, details =
          ok
            (Tools.execute_with_models_detailed ~provider_model:"" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call)
        in
        let child = child_details (require_details details) in
        assert (json_field "profile" child = Some (`String "other"));
        assert (json_field "thinking" child = Some (`String "medium"));
        assert (json_field "capabilities" child =
                  Some (`List [`String "read_file"]));
        let request =
          Yojson.Basic.from_string
            (read (Filename.concat sequence_dir "request-1.json"))
        in
        assert (request_tool_names request = ["read_file"]);
        let child_id = string_json_field "id" child in
        let session = read (Store.session_path directory child_id) in
        assert (contains session "\"profile\":\"other\"");
        assert (contains session "\"thinking\":\"medium\"")))

let test_subagent_role_profile_only () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        let config = write_role_model_config directory in
        let base_prompt = Filename.concat directory "base.md" in
        write base_prompt "profile-only base marker";
        Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
        Unix.putenv "BOILERPLATE_SUBAGENTS"
          (Yojson.Basic.to_string
             (`Assoc ["reviewer", `Assoc ["profile", `String "routine"]]));
        Unix.putenv "BOILERPLATE_PROFILE" "";
        Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" base_prompt;
        Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
        let sequence_dir =
          write_sequence_curl directory [model_response "profile-only child" []]
        in
        let call =
          control_call
            ["agent", `String "reviewer"; "tasks", `List [`String "work"]]
        in
        let _, details =
          ok
            (Tools.execute_with_models_detailed ~provider_model:"" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call)
        in
        let details = require_details details in
        assert (json_field "agent" details = Some (`String "reviewer"));
        let child = child_details details in
        assert (json_field "agent" child = Some (`String "reviewer"));
        assert (json_field "profile" child = Some (`String "routine"));
        assert (json_field "thinking" child = Some (`String "low"));
        let expected = default_subagent_tool_names () in
        assert (json_field "capabilities" child =
                Some (`List (List.map (fun name -> `String name) expected)));
        let request =
          Yojson.Basic.from_string
            (read (Filename.concat sequence_dir "request-1.json"))
        in
        assert (request_tool_names request = expected);
        let system_prompt = system_prompt_text request in
        assert (contains system_prompt "profile-only base marker");
        assert (not (contains system_prompt "## Subagent role:"));
        let child_id = string_json_field "id" child in
        let session = read (Store.session_path directory child_id) in
        assert (contains session "\"profile\":\"routine\"");
        assert (contains session "\"thinking\":\"low\"")))

let test_subagent_role_failures_precede_curl () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        let config = write_role_model_config directory in
        let invoked = Filename.concat directory "curl-invoked" in
        let _ =
          write_curl directory "role-validation-curl"
            "#!/bin/sh\n: > \"$CURL_INVOKED\"\n"
        in
        Unix.putenv "CURL_INVOKED" invoked;
        Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
        Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
        Unix.putenv "BOILERPLATE_PROFILE" "";
        Unix.putenv "BOILERPLATE_SUBAGENTS" "{}";
        expect_error "unknown subagent role"
          (execute_control directory config
             ["agent", `String "missing"; "tasks", `List [`String "work"]]);
        expect_error "invalid subagent role name"
          (execute_control directory config
             ["agent", `String "Bad_Name"; "tasks", `List [`String "work"]]);
        Unix.putenv "BOILERPLATE_SUBAGENTS" "not json";
        expect_error "malformed JSON"
          (execute_control directory config
             ["agent", `String "reviewer"; "tasks", `List [`String "work"]]);
        let missing = Filename.concat directory "missing-role.md" in
        Unix.putenv "BOILERPLATE_SUBAGENTS"
          (Yojson.Basic.to_string
             (`Assoc
                ["reviewer",
                 `Assoc ["system_prompt_file", `String missing]]));
        expect_error "missing"
          (execute_control directory config
             ["agent", `String "reviewer"; "tasks", `List [`String "work"]]);
        Unix.putenv "BOILERPLATE_SUBAGENTS"
          (Yojson.Basic.to_string
             (`Assoc
                ["reviewer", `Assoc ["profile", `String "missing-profile"]]));
        Unix.putenv "BOILERPLATE_PROFILES" "";
        expect_error "unknown model profile"
          (Tools.execute_with_models_detailed ~provider_model:""
             ~models_path:config ~session_dir:directory ~id:"parent"
             ~call:
               (control_call
                  ["agent", `String "reviewer";
                   "tasks", `List [`String "work"]]));
        assert (not (Sys.file_exists invoked))))

let test_subagent_role_background_details () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        Fun.protect
          ~finally:(fun () -> cleanup_control_children directory)
          (fun () ->
            let config = write_role_model_config directory in
            let base_prompt = Filename.concat directory "base.md" in
            let role_prompt = Filename.concat directory "role.md" in
            write base_prompt "background base marker";
            write role_prompt "background role marker";
            Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
            Unix.putenv "BOILERPLATE_SUBAGENTS" (role_environment role_prompt);
            Unix.putenv "BOILERPLATE_PROFILE" "";
            Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" base_prompt;
            Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
            Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
            let sequence_dir =
              write_sequence_curl directory [model_response "background role child" []]
            in
            use_fake_sandbox directory;
            let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
            let call =
              control_call
                ["action", `String "start"; "agent", `String "reviewer";
                 "tasks", `List [`String "work"]]
            in
            let _, details =
              ok
                (Tools.execute_with_models_detailed ~provider_model:""
                   ~models_path:config ~session_dir:directory ~id:"parent" ~call)
            in
            let details = require_details details in
            assert (json_field "agent" details = Some (`String "reviewer"));
            let child = child_details details in
            assert (json_field "agent" child = Some (`String "reviewer"));
            let id = string_json_field "id" child in
            let completed = wait_for_status directory config id "completed" in
            assert (json_field "agent" completed = Some (`String "reviewer"));
            let _, status_details = ok (status_control directory config ~id ()) in
            assert (json_field "agent" status_details = Some (`String "reviewer"));
            let request =
              Yojson.Basic.from_string
                (read (Filename.concat sequence_dir "request-1.json"))
            in
            let system_prompt = system_prompt_text request in
            assert (contains system_prompt "background base marker");
            assert (contains system_prompt "## Subagent role: reviewer");
            assert (contains system_prompt "background role marker");
            assert (request_tool_names request = ["read_file"]);
            let session = read (Store.session_path directory id) in
            assert (contains session "\"profile\":\"routine\"");
            assert (contains session "\"thinking\":\"medium\""))))


let test_subagent_resume_inherits_source_configuration () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        Fun.protect
          ~finally:(fun () -> cleanup_control_children directory)
          (fun () ->
            let config = write_role_model_config directory in
            let base_prompt = Filename.concat directory "base.md" in
            let role_prompt = Filename.concat directory "role.md" in
            write base_prompt "resume base marker";
            write role_prompt "resume role marker";
            Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
            Unix.putenv "BOILERPLATE_SUBAGENTS" (role_environment role_prompt);
            Unix.putenv "BOILERPLATE_PROFILE" "";
            Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" base_prompt;
            Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
            Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
            let sequence_dir =
              write_sequence_curl directory
                [model_response "source reply" []; model_response "resumed reply" []]
            in
            use_fake_sandbox directory;
            let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
            let _, source_details =
              ok
                (execute_control ~provider_model:"" directory config
                   ["action", `String "start"; "agent", `String "reviewer";
                    "tasks", `List [`String "work"]])
            in
            let source_id =
              string_json_field "id" (child_from_details source_details)
            in
            let _ = wait_for_status directory config source_id "completed" in
            let _, resumed_details =
              ok
                (execute_control ~provider_model:"" directory config
                   ["action", `String "resume"; "id", `String source_id;
                    "tasks", `List [`String "continue"]])
            in
            assert (json_field "action" resumed_details = Some (`String "resume"));
            let resumed_id =
              string_json_field "id" (child_from_details resumed_details)
            in
            let _ = wait_for_status directory config resumed_id "completed" in
            let header_config id =
              let header =
                ok (Store.read_header ~session_dir:directory ~id)
              in
              match json_field "subagent" header.Session.raw.json with
              | Some (`Assoc fields) -> `Assoc fields
              | _ -> failwith "subagent header configuration is missing"
            in
            let source_config = header_config source_id in
            let resumed_config = header_config resumed_id in
            List.iter
              (fun config ->
                assert (json_field "agent" config = Some (`String "reviewer"));
                assert
                  (json_field "allowed_tools" config
                   = Some (`List [`String "read_file"]));
                assert (json_field "profile" config = Some (`String "routine"));
                assert (json_field "thinking" config = Some (`String "medium")))
              [source_config; resumed_config];
            let request =
              Yojson.Basic.from_string
                (read (Filename.concat sequence_dir "request-2.json"))
            in
            assert (request_tool_names request = ["read_file"]);
            assert (contains (system_prompt_text request) "resume role marker"))))


let test_subagent_resume_inherits_environment_profile () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        Fun.protect
          ~finally:(fun () -> cleanup_control_children directory)
          (fun () ->
            let config = write_role_model_config directory in
            Unix.putenv "BOILERPLATE_PROFILES" role_profiles;
            Unix.putenv "BOILERPLATE_PROFILE" "routine";
            Unix.putenv "BOILERPLATE_SUBAGENTS" "";
            Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" "";
            Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
            Unix.putenv "BOILERPLATE_SUBAGENT_MAX_TURNS" "5";
            let sequence_dir =
              write_sequence_curl directory
                [model_response "environment source" []; model_response "environment resumed" []]
            in
            use_fake_sandbox directory;
            let _ = ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp") in
            let _, source_details =
              ok
                (execute_control ~provider_model:"" directory config
                   ["action", `String "start"; "tools", `List [`String "read_file"];
                    "tasks", `List [`String "work"]])
            in
            let source_id =
              string_json_field "id" (child_from_details source_details)
            in
            let _ = wait_for_status directory config source_id "completed" in
            Unix.putenv "BOILERPLATE_PROFILE" "";
            let _, resumed_details =
              ok
                (execute_control ~provider_model:"" directory config
                   ["action", `String "resume"; "id", `String source_id;
                    "tasks", `List [`String "continue"]])
            in
            let resumed_id =
              string_json_field "id" (child_from_details resumed_details)
            in
            let _ = wait_for_status directory config resumed_id "completed" in
            let header =
              ok (Store.read_header ~session_dir:directory ~id:resumed_id)
            in
            let config_json =
              match json_field "subagent" header.Session.raw.json with
              | Some (`Assoc fields) -> `Assoc fields
              | _ -> failwith "resumed subagent configuration is missing"
            in
            assert (json_field "profile" config_json = Some (`String "routine"));
            assert (json_field "thinking" config_json = Some (`String "low"));
            let request =
              Yojson.Basic.from_string
                (read (Filename.concat sequence_dir "request-2.json"))
            in
            assert (contains (Yojson.Basic.to_string request) "\"reasoning_effort\":\"low\""))))

let read_fd fd =
  let buffer = Buffer.create 64 in
  let chunk = Bytes.create 256 in
  let rec loop () =
    match Unix.read fd chunk 0 (Bytes.length chunk) with
    | 0 -> Buffer.contents buffer
    | n -> Buffer.add_subbytes buffer chunk 0 n; loop ()
  in
  loop ()

let max_turns_in_env overrides =
  let env =
    Array.to_list (Unix.environment ())
    |> List.filter
         (fun entry ->
           not
             (String.starts_with ~prefix:"BOILERPLATE_SUBAGENT_MAX_TURNS=" entry
              || String.starts_with ~prefix:"BOILERPLATE_MAX_TURNS=" entry))
    |> Array.of_list
    |> Array.append overrides
  in
  let out_r, out_w = Unix.pipe () in
  let err_r, err_w = Unix.pipe () in
  let pid =
    Unix.create_process_env Sys.executable_name
      [| Sys.executable_name; "--max-turns" |] env Unix.stdin out_w err_w
  in
  Unix.close out_w;
  Unix.close err_w;
  let output = read_fd out_r in
  let errors = read_fd err_r in
  Unix.close out_r;
  Unix.close err_r;
  let _, status = Unix.waitpid [] pid in
  assert (status = Unix.WEXITED 0);
  assert (errors = "");
  String.trim output

let test_subagent_max_turns_default_and_fallback () =
  assert (max_turns_in_env [||] = "250");
  assert (max_turns_in_env [| "BOILERPLATE_MAX_TURNS=37" |] = "37");
  assert
    (max_turns_in_env
       [| "BOILERPLATE_MAX_TURNS=37"; "BOILERPLATE_SUBAGENT_MAX_TURNS=12" |]
     = "12")

let run_standard_tests () =
  Test_support.run_tests
    [ test_subagent_max_turns_default_and_fallback; test_subagent_child_model_load_failure;
      test_subagent_child_uses_system_prompt;
      test_subagent_child_prompt_load_failure;
      test_subagent_endpoint_load_failure_stays_in_child;
      test_parallel_subagents;
      test_subagent_active_count_listener;
      test_subagent_timeout_kills_child;
      test_subagent_signal_kill;
      test_subagent_invalid_timeout_values;
      test_subagent_first_error_aborts_later_batches;
      test_subagent_child_create_failure;
      test_subagent_profile_selection;
      test_subagent_allowlist_profile_prompt_and_skills;
      test_subagent_direct_provider_details_use_effective_off;
      test_subagent_default_has_no_tool_schemas;
      test_subagent_default_tools_execute;
      test_subagent_no_role_empty_tools;
      test_subagent_start_default_tools;
      test_subagent_allowed_tools_metadata_and_isolation;
      test_subagent_validation_inheritance;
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
      test_subagent_inherits_project_attachment;
      test_subagent_start_status_and_partial_progress;
      test_subagent_steer_reaches_running_child;
      test_subagent_cancel_only_target_child;
      test_subagent_background_timeout;
      test_subagent_resume_inherits_environment_profile;
      test_subagent_resume_inherits_source_configuration;
      test_subagent_resume_after_timeout;
      test_subagent_resume_action_after_timeout;
      test_subagent_start_validates_resume_source_before_spawn;
      test_subagent_run_validates_resume_source_before_spawn;
      test_subagent_active_resume_source_after_todo;
      test_subagent_start_rejects_active_resume_source;
      test_subagent_read_and_wait_completed_child;
      test_subagent_wait_unknown_and_timeout_expiry;
      test_subagent_read_untracked_session_fallback;
      test_subagent_roles_lists_configured_roles;
      test_subagent_cancel_records_reason;
      test_subagent_parent_cancel_cleans_background;
      test_subagent_background_failure;
      test_subagent_exit_cleans_background_child;
      test_subagent_history_is_bounded;
      test_subagent_named_role_defaults;
      test_subagent_role_partial_inheritance;
      test_subagent_role_profile_only;
      test_subagent_role_explicit_overrides;
      test_subagent_role_empty_tools_override;
      test_subagent_role_failures_precede_curl;
      test_subagent_role_background_details;
      test_subagent_control_validation_and_schema ];
  print_endline "test_subagent: ok"

let () =
  if Array.length Sys.argv = 2 && Sys.argv.(1) = "--max-turns" then
    (match Subagent.subagent_max_turns () with
     | Ok value -> print_endline (string_of_int value)
     | Error error ->
       prerr_endline error;
       exit 1)
  else if Sys.getenv_opt "BOILERPLATE_TEST_SUBAGENT_RESULT_WRITE_FAILURE" = Some "1" then
    run_subagent_result_write_failure_case ()
  else
    run_standard_tests ()
