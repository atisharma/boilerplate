module Subagent = Ocaml_agent.Subagent
module Tool = Ocaml_agent.Tool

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
             ~tasks:["one"; "two"; "three"; "four"; "five"])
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
           ~tasks:["fail"]
       with
       | Error error -> assert (contains error "simulated failure")
       | Ok _ -> failwith "failing subagent was accepted");
      Unix.putenv "CURL" curl;
      (match Subagent.execute ~session_dir:directory ~parent_id:"parent"
               ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config ~tasks:[] with
       | Error _ -> ()
       | Ok _ -> failwith "empty subagent tasks were accepted");
      Unix.putenv "OCAML_AGENT_SUBAGENT_TIMEOUT" "0";
      match Subagent.execute ~session_dir:directory ~parent_id:"parent"
              ~provider_model:"ninfer-jupiter/nemochonk-nano" ~models_path:config ~tasks:["x"]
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
           ~tasks:[ "slow" ]))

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
           ~tasks:[ "doomed" ]))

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
               ~tasks:[ "x" ]))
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
           ~tasks:[ "one"; "two"; "three"; "four"; "five" ]);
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
           ~tasks:[ "x" ]))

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
           ~tasks:[ "x" ]);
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
           ~tasks:[ "x" ]);
      expect_error ("subagent exited with status 1: " ^ Filename.concat directory "missing.json")
        (Subagent.execute ~session_dir:directory ~parent_id:"parent"
           ~provider_model:"ninfer-jupiter/nemochonk-nano"
           ~models_path:(Filename.concat directory "missing.json")
           ~tasks:[ "x" ]);
      assert (not (Sys.file_exists invoked)))

let () =
  Test_support.run_tests
    [ test_subagent_child_model_load_failure;
      test_subagent_endpoint_load_failure_stays_in_child;
      test_parallel_subagents;
      test_subagent_timeout_kills_child;
      test_subagent_signal_kill;
      test_subagent_invalid_timeout_values;
      test_subagent_first_error_aborts_later_batches;
      test_subagent_child_create_failure ];
  print_endline "test_subagent: ok"
