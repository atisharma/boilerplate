module Model = Boilerplate.Model
module Model_profile = Boilerplate.Model_profile
module Context = Boilerplate.Context
module Store = Boilerplate.Store
module Session = Boilerplate.Session
module Runner = Boilerplate.Runner

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if Sys.is_directory path then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-model" "" in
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

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let config_path directory =
  let path = Filename.concat directory "models.json" in
  write path
    "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"secret\",\"models\":[{\"id\":\"model-name\"}]}}}";
  path

let test_usage_parsing_and_aggregation () =
  let usage =
    Model.usage_of_json
      (`Assoc
        ["prompt_tokens", `Int 12; "completion_tokens", `Int 3;
         "total_tokens", `Int 15; "prompt_tokens_details", `Assoc ["cached_tokens", `Int 4];
         "cache_creation_input_tokens", `Int 2])
  in
  assert (usage.Model.prompt_tokens = Some 12);
  assert (usage.Model.completion_tokens = Some 3);
  assert (usage.Model.total_tokens = Some 15);
  assert (usage.Model.cached_prompt_tokens = Some 4);
  assert (usage.Model.cache_creation_tokens = Some 2);
  assert (Model.has_usage usage);
  assert (not (Model.has_usage Model.empty_usage));
  let sum = Model.add_usage usage usage in
  assert (sum.Model.prompt_tokens = Some 24);
  assert (sum.Model.completion_tokens = Some 6);
  assert (sum.Model.total_tokens = Some 30);
  assert (sum.Model.cached_prompt_tokens = Some 8);
  assert (sum.Model.cache_creation_tokens = Some 4);
  assert
    (Yojson.Basic.to_string (Model.usage_to_json usage)
     = "{\"promptTokens\":12,\"completionTokens\":3,\"totalTokens\":15,\"cachedPromptTokens\":4,\"cacheCreationTokens\":2}")

let test_usage_cache_aliases_and_malformed_fields () =
  let usage =
    Model.usage_of_json
      (`Assoc
        ["input_tokens", `Int 20; "output_tokens", `Int 5;
         "input_tokens_details", `Assoc ["cached_tokens", `Int 6];
         "cache_read_input_tokens", `Int 7;
         "cache_creation_input_tokens", `Int 8;
         "total_tokens", `Float 25.0; "prompt_tokens", `Int (-1)])
  in
  assert (usage.Model.prompt_tokens = Some 34);
  assert (usage.Model.completion_tokens = Some 5);
  assert (usage.Model.total_tokens = None);
  assert (usage.Model.cached_prompt_tokens = Some 6);
  assert (usage.Model.cache_creation_tokens = Some 8);
  let derived =
    Model.usage_of_json
      (`Assoc ["prompt_cache_hit_tokens", `Int 9;
               "prompt_cache_miss_tokens", `Int 4;
               "cache_creation_input_tokens", `Int 0])
  in
  assert (derived.Model.prompt_tokens = Some 13);
  assert (derived.Model.cached_prompt_tokens = Some 9);
  let derived_cached =
    Model.usage_of_json
      (`Assoc ["prompt_tokens", `Int 10; "prompt_cache_miss_tokens", `Int 4;
               "cache_creation_input_tokens", `Int 0])
  in
  assert (derived_cached.Model.cached_prompt_tokens = Some 6);
  let derived_prompt =
    Model.usage_of_json
      (`Assoc ["prompt_tokens_details", `Assoc ["cached_tokens", `Int 4];
               "prompt_cache_miss_tokens", `Int 6;
               "cache_creation_input_tokens", `Int 0])
  in
  assert (derived_prompt.Model.prompt_tokens = Some 10);
  let missing_write =
    Model.usage_of_json
      (`Assoc ["prompt_tokens", `Int 100; "prompt_cache_miss_tokens", `Int 10])
  in
  assert (missing_write.Model.cached_prompt_tokens = Some 90);
  let missing_prompt_write =
    Model.usage_of_json
      (`Assoc ["prompt_cache_miss_tokens", `Int 10;
               "prompt_tokens_details", `Assoc ["cached_tokens", `Int 30]])
  in
  assert (missing_prompt_write.Model.prompt_tokens = Some 40);
  let anthropic =
    Model.usage_of_json
      (`Assoc ["input_tokens", `Int 20; "cache_read_input_tokens", `Int 6;
               "cache_creation_input_tokens", `Int 8])
  in
  assert (anthropic.Model.prompt_tokens = Some 34);
  assert (anthropic.Model.cached_prompt_tokens = Some 6);
  assert (anthropic.Model.cache_creation_tokens = Some 8);
  let malformed = Model.usage_of_json (`Assoc ["prompt_tokens", `String "bad"]) in
  assert (malformed = { Model.empty_usage with Model.cost = None })

let test_cost_calculation_and_json () =
  let close expected actual = assert (abs_float (expected -. actual) < 0.0000001) in
  let rates : Model.cost_rates =
    { input = 1.; output = 2.; cache_read = 0.1; cache_write = 0.5 }
  in
  let usage =
    { Model.prompt_tokens = Some 1_000_000; completion_tokens = Some 500_000;
      total_tokens = Some 1_500_000; cached_prompt_tokens = Some 200_000;
      cache_creation_tokens = Some 100_000; cost = None }
  in
  let cost =
    match Model.calculate_cost ~rates usage with
    | Ok (Some cost) -> cost
    | _ -> failwith "valid usage did not produce a cost"
  in
  close 0.7 cost.Model.input;
  close 1.0 cost.Model.output;
  close 0.02 cost.Model.cache_read;
  close 0.05 cost.Model.cache_write;
  close 1.77 cost.Model.total;
  let total, subtotal =
    Model.cost_totals (Some { calls = [Some cost] })
  in
  assert (total = Some cost.Model.total);
  assert (subtotal = Some cost.Model.total);
  let priced = { usage with Model.cost = Some { calls = [Some cost] } } in
  let decoded = Model.usage_of_json (Model.usage_to_json priced) in
  let total, subtotal = Model.cost_totals decoded.Model.cost in
  close 1.77 (Option.get total);
  close 1.77 (Option.get subtotal);
  let mixed =
    Model.add_cost_summary (Some { calls = [Some cost] })
      (Some Model.unknown_cost_summary)
  in
  let total, subtotal = Model.cost_totals mixed in
  assert (total = None);
  close 1.77 (Option.get subtotal);
  let legacy = Model.usage_of_json (`Assoc ["prompt_tokens", `Int 10]) in
  let combined = Model.add_usage legacy priced in
  let total, subtotal = Model.cost_totals combined.Model.cost in
  assert (total = None);
  close 1.77 (Option.get subtotal);
  let invalid_cost = { cost with Model.total = 999. } in
  let invalid_summary : Model.cost_summary option =
    Some { calls = [Some invalid_cost] }
  in
  let total, subtotal = Model.cost_totals invalid_summary in
  assert (total = None);
  assert (subtotal = None);
  let decoded =
    Model.usage_of_json
      (Model.usage_to_json { usage with Model.cost = invalid_summary })
  in
  let total, subtotal = Model.cost_totals decoded.Model.cost in
  assert (total = None);
  assert (subtotal = None);
  let tiny_invalid : Model.cost =
    { input = 0.0000005; output = 0.; cache_read = 0.; cache_write = 0.; total = 0. }
  in
  let tiny_summary : Model.cost_summary option =
    Some { calls = [Some tiny_invalid] }
  in
  let total, subtotal = Model.cost_totals tiny_summary in
  assert (total = None);
  assert (subtotal = None);
  let mixed_valid_invalid =
    Model.add_cost_summary (Some { calls = [Some cost] }) invalid_summary
  in
  let total, subtotal = Model.cost_totals mixed_valid_invalid in
  assert (total = None);
  close 1.77 (Option.get subtotal);
  let stored_unknown =
    Model.usage_of_json
      (`Assoc
         ["cost",
          `Assoc
            ["complete", `Bool true; "total", `Float 99.;
             "calls", `List [`Null]]])
  in
  let total, subtotal = Model.cost_totals stored_unknown.Model.cost in
  assert (total = None);
  assert (subtotal = None);
  let stored_bad_call =
    Model.usage_of_json
      (`Assoc
         ["cost",
          `Assoc
            ["calls",
             `List
               [`Assoc
                  ["input", `Float 1.; "output", `Float 1.;
                   "cacheRead", `Float 0.; "cacheWrite", `Float 0.;
                   "total", `Float 99.]]]])
  in
  let total, subtotal = Model.cost_totals stored_bad_call.Model.cost in
  assert (total = None);
  assert (subtotal = None);
  let no_cache =
    { usage with Model.cached_prompt_tokens = None;
      cache_creation_tokens = None; total_tokens = None }
  in
  (match Model.calculate_cost ~rates no_cache with
   | Ok None -> ()
   | _ -> failwith "absent cache counts were treated as zero");
  (match Model.calculate_cost ~missing_cache_is_zero:true ~rates no_cache with
   | Ok (Some cost) ->
     close 1.0 cost.Model.input;
     close 0.0 cost.Model.cache_read;
     close 0.0 cost.Model.cache_write
   | _ -> failwith "explicit zero-cache policy was not applied");
  (match Model.calculate_cost ~rates { usage with Model.prompt_tokens = None } with
   | Ok None -> ()
   | _ -> failwith "missing prompt count produced a precise cost");
  (match Model.calculate_cost ~rates
           { usage with Model.cached_prompt_tokens = Some 900_000;
             cache_creation_tokens = Some 200_000 }
   with
   | Error error -> assert (contains error "exceed")
   | _ -> failwith "inconsistent cache counts were accepted");
  (match Model.calculate_cost ~rates { usage with Model.total_tokens = Some 1 } with
   | Error error -> assert (contains error "inconsistent")
   | _ -> failwith "inconsistent total was accepted");
  (match Model.calculate_cost ~rates { usage with Model.prompt_tokens = Some (-1) } with
   | Error error -> assert (contains error "non-negative")
   | _ -> failwith "negative token count was accepted");
  let huge_rates : Model.cost_rates =
    { input = max_float; output = 0.; cache_read = 0.; cache_write = 0. }
  in
  let huge_usage =
    { usage with Model.prompt_tokens = Some max_int;
      completion_tokens = Some 0; total_tokens = Some max_int;
      cached_prompt_tokens = Some 0; cache_creation_tokens = Some 0 }
  in
  match Model.calculate_cost ~rates:huge_rates huge_usage with
  | Error error -> assert (contains error "not finite")
  | _ -> failwith "non-finite calculated cost was accepted"

let test_cost_registry_parsing () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "cost-models.json" in
      let write_config cost =
        write path
          ("{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\","
           ^ "\"models\":[{\"id\":\"model\"" ^ cost ^ "}]}}}")
      in
      write_config
        ",\"cost\":{\"input\":1,\"output\":2.5,\"cacheRead\":0.1,\"cacheWrite\":0.5}";
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      (match config.Model.cost with
       | Some rates ->
         assert (rates.Model.input = 1.);
         assert (rates.Model.output = 2.5);
         assert (rates.Model.cache_read = 0.1);
         assert (rates.Model.cache_write = 0.5)
       | None -> failwith "valid cost rates were ignored");
      write_config "";
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      assert (config.Model.cost = None);
      write_config ",\"cost\":null";
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      assert (config.Model.cost = None);
      let expect_error cost fragment =
        write_config cost;
        match Model.load ~path ~provider_model:"local/model" with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("accepted invalid cost declaration: " ^ cost)
      in
      expect_error ",\"cost\":{\"input\":1}" "missing field";
      expect_error
        ",\"cost\":{\"input\":-1,\"output\":2,\"cacheRead\":0,\"cacheWrite\":0}"
        "finite non-negative";
      expect_error
        ",\"cost\":{\"input\":1,\"output\":2,\"cacheRead\":0,\"cacheWrite\":0,\"tiers\":[]}"
        "unsupported field";
      expect_error
        ",\"cost\":{\"input\":1,\"input\":2,\"output\":2,\"cacheRead\":0,\"cacheWrite\":0}"
        "duplicate field";
      expect_error ",\"cost\":true" "must be an object")

let test_load_requires_configured_model () =
  with_temp_dir (fun directory ->
      let path = config_path directory in
      let config = ok (Model.load ~path ~provider_model:"local/model-name") in
      assert (config.Model.base_url = "http://127.0.0.1:9/v1");
      assert (config.Model.api_key = Some "secret");
      (* Any provider/model present in the configuration loads; there is no
         separate allowlist. Unconfigured ones are rejected by the config. *)
      let expect_unconfigured = function
        | Error error -> assert (contains error "model provider is not present in models.json")
        | Ok _ -> failwith "unconfigured model was accepted"
      in
      expect_unconfigured (Model.load ~path ~provider_model:"mistral/mistral-large");
      let cloud_path = Filename.concat directory "cloud.json" in
      write cloud_path
        "{\"providers\":{\"mistral\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"key\",\"models\":[{\"id\":\"mistral-large\"}]}}}";
      let cloud =
        ok (Model.load ~path:cloud_path ~provider_model:"mistral/mistral-large")
      in
      assert (cloud.Model.base_url = "http://127.0.0.1:9/v1");
      assert (cloud.Model.model_id = "mistral-large"))

let test_model_and_runner_use_local_curl_without_exposing_key () =
  with_temp_dir (fun directory ->
      let config_path = config_path directory in
      let config = ok (Model.load ~path:config_path ~provider_model:"local/model-name") in
      let config = { config with Model.api_key = Some "!printf command-key" } in
      let curl = Filename.concat directory "fake-curl" in
      let args_log = Filename.concat directory "args.log" in
      let request_log = Filename.concat directory "request.log" in
      let header_log = Filename.concat directory "header.log" in
      write curl
        "#!/bin/sh\n\
         if [ \"${CURL_FAIL:-0}\" = \"1\" ]; then\n\
           printf 'simulated failure\\n' >&2\n\
           exit 22\n\
         fi\n\
         out=\n\
         request=\n\
         header=\n\
         : > \"$CURL_ARGS_LOG\"\n\
         for arg in \"$@\"; do printf '%s\\n' \"$arg\" >> \"$CURL_ARGS_LOG\"; done\n\
         while [ $# -gt 0 ]; do\n\
           case \"$1\" in\n\
             --output) out=$2; shift 2 ;;\n\
             --config) header=$2; shift 2 ;;\n\
             --data-binary) request=$2; shift 2 ;;\n\
             *) shift ;;\n\
           esac\n\
         done\n\
         request=${request#@}\n\
         cp \"$request\" \"$CURL_REQUEST_LOG\"\n\
         header=${header#@}\n\
         cp \"$header\" \"$CURL_HEADER_LOG\"\n\
         if [ -n \"${CURL_SEQUENCE_DIR:-}\" ]; then\n\
           count=0\n\
           if [ -f \"$CURL_SEQUENCE_DIR/count\" ]; then count=$(cat \"$CURL_SEQUENCE_DIR/count\"); fi\n\
           count=$((count + 1))\n\
           printf '%s' \"$count\" > \"$CURL_SEQUENCE_DIR/count\"\n\
           cp \"$CURL_SEQUENCE_DIR/response-$count.json\" \"$out\"\n\
         elif [ -n \"${CURL_RESPONSE_FILE:-}\" ]; then\n\
           cp \"$CURL_RESPONSE_FILE\" \"$out\"\n\
         else\n\
           printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"fake reply\"}}]}' > \"$out\"\n\
         fi\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_ARGS_LOG" args_log;
      Unix.putenv "CURL_REQUEST_LOG" request_log;
      Unix.putenv "CURL_HEADER_LOG" header_log;
      let messages =
        [{ Context.role = "user"; content = `String "hello";
           tool_call_id = None; tool_name = None; tool_calls = []; details = None;
           thinking = None }]
      in
      let reply = ok (Model.complete config ~messages) in
      assert (reply = "fake reply");
      let args = read args_log in
      assert (not (contains args "secret"));
      let request = read request_log in
      assert (contains request "model-name");
      assert (contains request "hello");
      let header = read header_log in
      assert (contains header "Bearer command-key");
      assert (not (contains args "command-key"));
      assert (contains args "--resolve");
      assert (contains args "127.0.0.1:9:127.0.0.1");
      assert (contains args "--max-time");
      let response_path = Filename.concat directory "tool-response.json" in
      write response_path
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"call1\",\"type\":\"function\",\"function\":{\"name\":\"shell\",\"arguments\":\"{\\\"command\\\":\\\"printf tool-output\\\"}\"}}]}}]}";
      Unix.putenv "CURL_RESPONSE_FILE" response_path;
      let detailed =
        ok (Model.complete_detailed ~on_text_delta:(fun _ -> ()) config ~messages ~tools:[])
      in
      assert (List.length detailed.Model.tool_calls = 1);
      let call = List.hd detailed.Model.tool_calls in
      assert (call.Model.name = "shell");
      assert (contains (Yojson.Basic.to_string call.Model.arguments) "tool-output");
      Unix.putenv "CURL_RESPONSE_FILE" "";
      let session_dir = Filename.concat directory "sessions" in
      let _ = ok (Store.create ~session_dir ~id:"demo" ~cwd:"/tmp/work") in
      let reply =
        ok
          (Runner.run ~session_dir ~id:"demo"
             ~provider_model:"local/model-name" ~models_path:config_path
             ~prompt:"hello runner")
      in
      assert (reply = "fake reply");
      let session = ok (Store.read ~session_dir ~id:"demo") in
      assert (List.length session.Session.entries = 3);
      let sequence_dir = Filename.concat directory "sequence" in
      Unix.mkdir sequence_dir 0o755;
      write (Filename.concat sequence_dir "response-1.json")
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"call1\",\"type\":\"function\",\"function\":{\"name\":\"shell\",\"arguments\":\"{\\\"command\\\":\\\"printf tool-output > tool-result.txt\\\"}\"}}]}}]}";
      write (Filename.concat sequence_dir "response-2.json")
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"done\"}}]}";
      let fake_sandbox = Filename.concat directory "fake-sandbox" in
      write fake_sandbox
        "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod fake_sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" fake_sandbox;
      Unix.putenv "CURL_SEQUENCE_DIR" sequence_dir;
      let tools_dir = Filename.concat directory "tools" in
      let _ = ok (Store.create ~session_dir:tools_dir ~id:"demo" ~cwd:"/tmp/work") in
      let tool_reply =
        ok
          (Runner.run_tools ~session_dir:tools_dir ~id:"demo"
             ~provider_model:"local/model-name" ~models_path:config_path
             ~prompt:"use shell")
      in
      assert (tool_reply = "done");
      let tool_session = ok (Store.read ~session_dir:tools_dir ~id:"demo") in
      assert (List.length tool_session.Session.entries = 5);
      let tool_output =
        Filename.concat (Store.workspace_path tools_dir "demo") "tool-result.txt"
      in
      assert (read tool_output = "tool-output");
      let final_request = read request_log in
      assert (contains final_request "tool_call_id");
      assert (contains final_request "\"role\":\"tool\",\"content\":\"");
      Unix.putenv "CURL_SEQUENCE_DIR" "";
      let failure_dir = Filename.concat directory "failure" in
      let failure_path = ok (Store.create ~session_dir:failure_dir ~id:"demo" ~cwd:"/tmp/work") in
      let before = read failure_path in
      Unix.putenv "CURL_FAIL" "1";
      (match
         Runner.run ~session_dir:failure_dir ~id:"demo"
           ~provider_model:"local/model-name" ~models_path:config_path
           ~prompt:"must not persist"
       with
       | Error _ -> assert (read failure_path = before)
       | Ok _ -> failwith "failed model call persisted a prompt");
      let tools_failure_dir = Filename.concat directory "tools-failure" in
      let tools_failure_path = ok (Store.create ~session_dir:tools_failure_dir ~id:"demo" ~cwd:"/tmp/work") in
      let tools_before = read tools_failure_path in
      (match
         Runner.run_tools ~session_dir:tools_failure_dir ~id:"demo"
           ~provider_model:"local/model-name" ~models_path:config_path
           ~prompt:"must not persist tools"
       with
       | Error _ -> assert (read tools_failure_path = tools_before)
       | Ok _ -> failwith "failed tool model call persisted a prompt");
      Unix.putenv "CURL_FAIL" "0";
      let hard_dir = Filename.concat directory "hard-tool" in
      let _ = ok (Store.create ~session_dir:hard_dir ~id:"demo" ~cwd:"/tmp/work") in
      let hard_sequence = Filename.concat directory "hard-sequence" in
      Unix.mkdir hard_sequence 0o755;
      write (Filename.concat hard_sequence "response-1.json")
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"bad-call\",\"type\":\"function\",\"function\":{\"name\":\"unknown\",\"arguments\":\"{}\"}}]}}]}";
      write (Filename.concat hard_sequence "response-2.json")
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"done\"}}]}";
      Unix.putenv "CURL_SEQUENCE_DIR" hard_sequence;
      let reply =
        ok
          (Runner.run_tools ~session_dir:hard_dir ~id:"demo"
             ~provider_model:"local/model-name" ~models_path:config_path
             ~prompt:"trigger tool failure")
      in
      assert (reply = "done");
      let session = ok (Store.read ~session_dir:hard_dir ~id:"demo") in
      assert (List.length session.Session.entries = 5);
      assert
        (List.exists
           (fun entry ->
             contains (Yojson.Basic.to_string (Session.json entry)) "\"isError\":true")
           session.Session.entries);
      assert
        (List.exists
           (fun entry -> entry.Session.kind = "usage")
           session.Session.entries);
      (* Drive a split, malformed streaming call through the real parser and
         the runner's tool loop. *)
      let streaming_tools_dir = Filename.concat directory "streaming-tools" in
      let _ =
        ok (Store.create ~session_dir:streaming_tools_dir ~id:"demo" ~cwd:"/tmp/work")
      in
      let streaming_sequence = Filename.concat directory "streaming-sequence" in
      Unix.mkdir streaming_sequence 0o755;
      write (Filename.concat streaming_sequence "response-1.json")
        ("data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"stream-bad\",\"function\":{\"name\":\"shell\"}}]}}]}\n\n"
         ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"{\"}}]}}]}\n\n"
         ^ "data: [DONE]\n");
      write (Filename.concat streaming_sequence "response-2.json")
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"done\"}}]}";
      Unix.putenv "CURL_SEQUENCE_DIR" streaming_sequence;
      let streaming_reply =
        ok
          (Runner.run_tools ~session_dir:streaming_tools_dir ~id:"demo"
             ~provider_model:"local/model-name" ~models_path:config_path
             ~prompt:"use streamed tool")
      in
      assert (streaming_reply = "done");
      let streaming_session =
        ok (Store.read ~session_dir:streaming_tools_dir ~id:"demo")
      in
      assert
        (List.exists
           (fun entry ->
             contains (Yojson.Basic.to_string (Session.json entry))
               "invalid tool call arguments")
           streaming_session.Session.entries);
      Unix.putenv "CURL_SEQUENCE_DIR" "")

let test_base_url_validation () =
  ok (Model.validate_base_url "http://127.0.0.1:9/v1");
  ok (Model.validate_base_url "http://localhost:7003/v1");
  ok (Model.validate_base_url "http://[::1]/v1");
  ok (Model.validate_base_url "https://93.184.216.34/v1");
  (match Model.validate_base_url "http://93.184.216.34/v1" with
   | Error error -> assert (contains error "loopback or private-network")
   | Ok () -> failwith "public HTTP URL was accepted");
  (match Model.validate_base_url "https://169.254.169.254/latest" with
   | Error _ -> ()
   | Ok () -> failwith "public HTTPS link-local address was accepted");
  (match Model.validate_base_url "http://169.254.169.254/latest" with
   | Error _ -> ()
   | Ok () -> failwith "link-local metadata address was accepted");
  (match Model.validate_base_url "http://192.0.2.1/v1" with
   | Error _ -> ()
   | Ok () -> failwith "cloud URL was accepted");
  (match Model.validate_base_url "http://user@127.0.0.1/v1" with
   | Error _ -> ()
   | Ok () -> failwith "URL userinfo was accepted");
  match Model.validate_base_url "http://[::1]junk/v1" with
  | Error _ -> ()
  | Ok () -> failwith "IPv6 trailing junk was accepted"

let test_credential_command_failures () =
  with_temp_dir (fun directory ->
      let path = config_path directory in
      let config = ok (Model.load ~path ~provider_model:"local/model-name") in
      let failing = { config with Model.api_key = Some "!/bin/false" } in
      (match Model.complete failing ~messages:[] with
       | Error error -> assert (contains error "status 1")
       | Ok _ -> failwith "failed credential command was accepted");
      let marker = Filename.concat directory "injected" in
      let injected =
        { config with Model.api_key = Some ("!printf safe; touch " ^ marker) }
      in
      match Model.complete injected ~messages:[] with
      | Error error ->
        assert (contains error "unsupported shell syntax");
        assert (not (Sys.file_exists marker))
      | Ok _ -> failwith "shell metacharacters were accepted")

let test_model_base_url_override () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "models.json" in
      write path
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\",\"baseUrl\":\"http://127.0.0.1:10/v1\"}]}}}";
      let config = ok (Model.load ~path ~provider_model:"local/model-name") in
      assert (config.Model.base_url = "http://127.0.0.1:10/v1"))

let expect_load_error path provider_model fragment =
  match Model.load ~path ~provider_model with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("load accepted " ^ provider_model ^ " expected to fail with: " ^ fragment)

let test_context_window_parsing () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "context-window.json" in
      let write_context value =
        write path
          ("{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"model\","
           ^ "\"contextWindow\":" ^ value ^ "}]}}}")
      in
      write_context "4096";
      let config =
        ok (Model.load ~path ~provider_model:"local/model")
      in
      assert (config.Model.context_window = Some 4096);
      List.iter
        (fun value ->
          write_context value;
          expect_load_error path "local/model"
            "model contextWindow must be a positive integer")
        ["0"; "-1"; "1.5"; "\"large\""; "true"];
      write_context "null";
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      assert (config.Model.context_window = None))

let test_credential_key_forms () =
  (* A None key sends no Authorization header; literal keys do (including
     an empty string, which sends an empty bearer); command keys are
     validated before any curl runs. *)
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let header_log = Filename.concat directory "header.log" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nheader=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --config) header=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nheader=${header#@}\ncp \"$header\" \"$CURL_HEADER_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_HEADER_LOG" header_log;
      let messages =
        [{ Context.role = "user"; content = `String "hello";
           tool_call_id = None; tool_name = None; tool_calls = []; details = None;
           thinking = None }]
      in
      let complete_with key =
        Model.complete { config with Model.api_key = key } ~messages
      in
      let header_for key =
        match complete_with key with
        | Ok _ -> read header_log
        | Error error -> failwith ("complete failed for key: " ^ error)
      in
      assert (not (contains (header_for None) "Authorization"));
      (* An empty string is a literal key, not absence: it sends an empty bearer. *)
      assert (contains (header_for (Some "")) "Authorization: Bearer \"");
      assert (contains (header_for (Some "literal")) "Authorization: Bearer literal");
      let expect_error key fragment =
        match complete_with key with
        | Error error -> assert (error = fragment)
        | Ok _ -> failwith "credential command was accepted"
      in
      expect_error (Some "!") "credential command is empty";
      expect_error (Some "!   ") "credential command is empty";
      expect_error (Some "!true") "credential command returned an empty key";
      List.iter
        (fun character ->
          expect_error (Some ("!printf safe" ^ String.make 1 character))
            "credential command contains unsupported shell syntax")
        [';'; '&'; '|'; '<'; '>'; '`'; '$'; '('; ')'; '{'; '}'; '['; ']'; '*'; '?'; '~'; '#'; '\\'; '\''; '"'; '\n'; '\r'])

let test_complete_detailed_default_curl_and_file_modes () =
  (* With CURL unset, complete_detailed uses curl from PATH; the request
     and header temp files are created mode 0600. The check runs in a
     child process with a filtered environment, so no variable has to be
     unset in this process. *)
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
      let bindir = Filename.concat directory "bin" in
      Unix.mkdir bindir 0o755;
      let mode_log = Filename.concat directory "modes.log" in
      let curl = Filename.concat bindir "curl" in
      write curl
        "#!/bin/sh\nout=\nrequest=\nheader=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    --config) header=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\nheader=${header#@}\nprintf '%s\\n' \"request:$(stat -c %a \"$request\")\" \"header:$(stat -c %a \"$header\")\" > \"$MODE_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      let _ =
        ok (Store.create ~session_dir:directory ~id:"default-curl" ~cwd:"/tmp/work")
      in
      let exe =
        Unix.realpath
          (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")
      in
      let path =
        match Sys.getenv_opt "PATH" with
        | Some value -> bindir ^ ":" ^ value
        | None -> bindir
      in
      let env =
        List.filter
          (fun entry ->
            not
              (List.exists
                 (fun prefix -> String.starts_with ~prefix entry)
                 ["CURL="; "PATH="; "MODE_LOG="; "BOILERPLATE_MODELS=";
                  "BOILERPLATE_MODEL_CONNECT_TIMEOUT="; "BOILERPLATE_MODEL_TIMEOUT="]))
          (Array.to_list (Unix.environment ()))
        |> List.cons ("PATH=" ^ path)
        |> List.cons ("MODE_LOG=" ^ mode_log)
        |> List.cons ("BOILERPLATE_MODELS=" ^ config)
        |> Array.of_list
      in
      let arguments =
        [| exe; "--session-dir"; directory; "run"; "default-curl";
           "local/model-name"; "hello" |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments env
      in
      close_out server_in;
      let read_channel channel =
        let fd = Unix.descr_of_in_channel channel in
        let buffer = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let rec loop () =
          let count = Unix.read fd chunk 0 (Bytes.length chunk) in
          if count > 0 then (
            Buffer.add_subbytes buffer chunk 0 count;
            loop ())
        in
        loop ();
        Buffer.contents buffer
      in
      let output = read_channel server_out in
      let errors = read_channel server_err in
      let status = Unix.close_process_full (server_out, server_in, server_err) in
      assert (match status with Unix.WEXITED 0 -> true | _ -> false);
      assert (errors = "");
      assert (output = "ok\n");
      let modes = read mode_log in
      assert (contains modes "request:600");
      assert (contains modes "header:600"))


let test_default_curl_ignores_inherited_timeouts () =
  Unix.putenv "BOILERPLATE_MODEL_CONNECT_TIMEOUT" "abc";
  Unix.putenv "BOILERPLATE_MODEL_TIMEOUT" "abc";
  test_complete_detailed_default_curl_and_file_modes ()

let test_complete_detailed_timeouts_and_headers () =
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let args_log = Filename.concat directory "args.log" in
      let header_log = Filename.concat directory "header.log" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nheader=\n: > \"$CURL_ARGS_LOG\"\nfor arg in \"$@\"; do printf '%s\\n' \"$arg\" >> \"$CURL_ARGS_LOG\"; done\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --config) header=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nheader=${header#@}\ncp \"$header\" \"$CURL_HEADER_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_ARGS_LOG" args_log;
      Unix.putenv "CURL_HEADER_LOG" header_log;
      let messages =
        [{ Context.role = "user"; content = `String "hello";
           tool_call_id = None; tool_name = None; tool_calls = []; details = None;
           thinking = None }]
      in
      let previous = List.map (fun name -> name, Sys.getenv_opt name)
          ["BOILERPLATE_MODEL_CONNECT_TIMEOUT"; "BOILERPLATE_MODEL_TIMEOUT"] in
      (* Restoring to "" would itself be an invalid timeout, so fall back
         to a valid default when the variable was previously unset. *)
      let restore () =
        List.iter
          (fun (name, value) ->
            match value with
            | Some value -> Unix.putenv name value
            | None -> Unix.putenv name "10")
          previous
      in
      Fun.protect ~finally:restore (fun () ->
          let complete_with key =
            Model.complete { config with Model.api_key = key } ~messages
          in
          let set name value = Unix.putenv name value in
          (* Invalid timeout values are rejected before curl runs. *)
          List.iter
            (fun (name, value) ->
              set "BOILERPLATE_MODEL_CONNECT_TIMEOUT"
                (if name = "BOILERPLATE_MODEL_CONNECT_TIMEOUT" then value else "10");
              set "BOILERPLATE_MODEL_TIMEOUT"
                (if name = "BOILERPLATE_MODEL_TIMEOUT" then value else "10");
              match complete_with None with
              | Error error ->
                assert (contains error (name ^ " must be a positive integer"))
              | Ok _ -> failwith ("invalid timeout accepted: " ^ name))
            [ ("BOILERPLATE_MODEL_CONNECT_TIMEOUT", "abc");
              ("BOILERPLATE_MODEL_CONNECT_TIMEOUT", "0");
              ("BOILERPLATE_MODEL_TIMEOUT", "-1") ];
          (* Valid timeouts reach curl as --connect-timeout and --max-time. *)
          set "BOILERPLATE_MODEL_CONNECT_TIMEOUT" "3";
          set "BOILERPLATE_MODEL_TIMEOUT" "4";
          assert (ok (complete_with None) = "ok");
          assert (contains (read args_log) "--connect-timeout\n3");
          assert (contains (read args_log) "--max-time\n4");
          assert (contains (read args_log) "--no-buffer");
          (* Header values are escaped for the curl config file. *)
          assert (ok (complete_with (Some "a\"b\\c\nd\re")) = "ok");
          assert (contains (read header_log) "Authorization: Bearer a\\\"b\\\\c\\nd\\re");
          (* IPv6 hosts and addresses are bracketed in --resolve. *)
          let path = Filename.concat directory "models6.json" in
          write path
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://[::1]:9/v1\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}";
          let ipv6_config =
            ok (Model.load ~path ~provider_model:"local/model-name")
          in
          assert (ok (Model.complete ipv6_config ~messages) = "ok");
          assert (contains (read args_log) "--resolve");
          assert (contains (read args_log) "[::1]:9:[::1]"))
    )


let test_complete_detailed_serializes_requests () =
  (* api_message is exercised through complete_detailed with a fake curl
     that captures the --data-binary request and returns a plain reply. *)
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let request_log = Filename.concat directory "request.log" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_REQUEST_LOG" request_log;
      let message role content tool_call_id tool_name tool_calls =
        { Context.role; content; tool_call_id; tool_name; tool_calls; details = None;
          thinking = None }
      in
      let complete messages =
        let result =
          Model.complete_detailed ~on_text_delta:(fun _ -> ()) config ~messages ~tools:[]
        in
        result, read request_log
      in
      let expect_request messages check =
        match complete messages with
        | Ok _, request -> check request
        | Error error, _ -> failwith ("complete_detailed rejected messages: " ^ error)
      in
      expect_request []
        (fun request ->
          assert (contains request "\"stream_options\":{\"include_usage\":true}"));
      let expect_error messages fragment =
        match complete messages with
        | Error error, _ -> assert (contains error fragment)
        | Ok _, _ ->
          failwith
            ("complete_detailed accepted messages expected to fail with: " ^ fragment)
      in
      let text_block text =
        `Assoc ["type", `String "text"; "text", `String text]
      in
      let tool_block id name arguments =
        `Assoc
          ["type", `String "toolCall"; "id", `String id; "name", `String name;
           "arguments", arguments]
      in
      (* Tool results become role tool with text content and a name when set. *)
      expect_request
        [ message "toolResult" (`List [text_block "result text"]) (Some "c1")
            (Some "web_search") [] ]
        (fun request ->
          assert (contains request "\"role\":\"tool\"");
          assert (contains request "\"content\":\"result text\"");
          assert (contains request "\"tool_call_id\":\"c1\"");
          assert (contains request "\"name\":\"web_search\""));
      expect_request
        [ message "toolResult" (`String "plain") (Some "c2") None [] ]
        (fun request ->
          assert (contains request "\"role\":\"tool\"");
          assert (not (contains request "\"name\":")));
      expect_request
        [ message "user" (`String "a\xC1\x80b") None None [] ]
        (fun request ->
          assert (contains request "a\xEF\xBF\xBD\xEF\xBF\xBDb");
          assert (not (contains request "\xC1")));
      (* A message with both a tool result id and tool calls is rejected. *)
      expect_error
        [ message "assistant" (`String "") (Some "c1") None [tool_block "c1" "t" (`Assoc [])] ]
        "message has both a tool result id and tool calls";
      (* Tool-call blocks are filtered from content; calls are re-encoded. *)
      expect_request
        [ message "assistant"
            (`List [text_block "thinking";
                    tool_block "c1" "shell" (`Assoc ["command", `String "true"])])
            None None
            [tool_block "c1" "shell" (`Assoc ["command", `String "true"])] ]
        (fun request ->
          let expected =
            "\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"shell\",\"arguments\":\"{\\\"command\\\":\\\"true\\\"}\"}}]"
          in
          assert (contains request "\"role\":\"assistant\"");
          assert (contains request "\"thinking\"");
          assert (contains request expected);
          assert (not (contains request "\"toolCall\"")));
      (* Empty list content with tool calls becomes an empty string. *)
      expect_request
        [ message "assistant" (`List []) None None
            [tool_block "c1" "shell" (`String "{}")] ]
        (fun request -> assert (contains request "\"content\":\"\""));
      (* String-encoded arguments are parsed and re-encoded. *)
      expect_request
        [ message "assistant" (`String "") None None
            [tool_block "c1" "shell" (`String "{\"a\":1}")] ]
        (fun request -> assert (contains request "\"arguments\":\"{\\\"a\\\":1}\""));
      expect_error
        [ message "assistant" (`String "") None None
            [tool_block "c1" "shell" (`String "not json")] ]
        "Invalid token";
      expect_error
        [ message "assistant" (`String "") None None
            [ `Assoc ["type", `String "toolCall"; "name", `String "shell";
                      "arguments", `Assoc []] ] ]
        "missing string field id";
      expect_error
        [ message "assistant" (`String "") None None
            [tool_block "" "shell" (`Assoc [])] ]
        "tool call id and name must be non-empty";
      expect_error
        [ message "assistant" (`String "") None None
            [tool_block "c1" "shell" (`Assoc []);
             tool_block "c1" "shell" (`Assoc [])] ]
        "duplicate tool call id c1";
      expect_error
        [ message "assistant" (`String "") None None
            [ `Assoc ["type", `String "toolCall"; "id", `String "c1";
                      "name", `String "shell"] ] ]
        "tool call block has no arguments";
      (* A bad later message fails the whole request. *)
      expect_error
        [ message "user" (`String "hello") None None [];
          message "assistant" (`String "") None None
            [ `Assoc ["type", `String "toolCall"; "name", `String "shell";
                      "arguments", `Assoc []] ] ]
        "missing string field id")

let test_complete_detailed_parses_responses () =
  (* parse_response is exercised through complete_detailed with a fake
     curl that copies a response file to --output. *)
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      let response_file = Filename.concat directory "response.json" in
      Unix.putenv "CURL_RESPONSE_FILE" response_file;
      let messages =
        [{ Context.role = "user"; content = `String "hello";
           tool_call_id = None; tool_name = None; tool_calls = []; details = None;
           thinking = None }]
      in
      let complete text =
        write response_file text;
        Model.complete_detailed ~on_text_delta:(fun _ -> ()) config ~messages ~tools:[]
      in
      let expect_error text fragment =
        match complete text with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("complete_detailed accepted response expected to fail: " ^ text)
      in
      let expect_ok text check =
        match complete text with
        | Ok response -> check response
        | Error error -> failwith ("complete_detailed rejected response: " ^ error)
      in
      expect_error "not json" "Invalid token";
      expect_error "{}" "model response has no choices";
      expect_error "{\"choices\":[]}" "model response has no choices";
      expect_error "{\"choices\":[{}]}" "model response choice has no message";
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":\"x\"}}]}"
        "model response tool_calls must be an array";
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":[{\"function\":{\"name\":\"t\",\"arguments\":{}}}]}}]}"
        "missing string field id";
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":[{\"id\":\"c1\"}]}}]}"
        "tool call has no function object";
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":[{\"id\":\"c1\",\"function\":{\"arguments\":{}}}]}}]}"
        "missing string field name";
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":[{\"id\":\"c1\",\"function\":{\"name\":\"t\"}}]}}]}"
        "tool call has no arguments";
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"kept\",\"tool_calls\":[{\"id\":\"bad\",\"function\":{\"name\":\"t\",\"arguments\":\"not json\"}},{\"id\":\"good\",\"function\":{\"name\":\"u\",\"arguments\":{\"x\":1}}}]}}]}"
        (fun response ->
          assert (response.Model.text = "kept");
          assert (List.length response.Model.tool_calls = 2);
          let bad = List.nth response.Model.tool_calls 0 in
          let good = List.nth response.Model.tool_calls 1 in
          assert (bad.Model.id = "bad");
          assert (bad.Model.arguments = `Assoc []);
          (match bad.Model.argument_error with
           | Some error -> assert (contains error "Invalid token")
           | None -> failwith "malformed arguments did not produce an error");
          assert (good.Model.id = "good");
          assert (good.Model.argument_error = None);
          assert (good.Model.arguments = `Assoc ["x", `Int 1]));
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":[{\"id\":\"\",\"function\":{\"name\":\"t\",\"arguments\":{}}}]}}]}"
        "tool call id and name must be non-empty";
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":[{\"id\":\"c1\",\"function\":{\"name\":\"t\",\"arguments\":{}}},{\"id\":\"c1\",\"function\":{\"name\":\"u\",\"arguments\":{}}}]}}]}"
        "duplicate tool call id c1";
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":null}"
        (fun response ->
          assert (response.Model.usage.Model.prompt_tokens = None);
          assert (response.Model.usage.Model.cost = Some Model.unknown_cost_summary));
      expect_ok "{\"choices\":[{\"message\":{\"content\":null}}]}" (fun response ->
          assert (response.Model.text = "");
          assert (response.Model.tool_calls = []);
          assert
            ({ response.Model.usage with Model.cost = Some Model.empty_cost_summary }
             = Model.empty_usage);
          assert (response.Model.usage.Model.cost = Some Model.unknown_cost_summary));
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":11,\"completion_tokens\":2,\"total_tokens\":13,\"prompt_tokens_details\":{\"cached_tokens\":4},\"cache_creation_input_tokens\":1}}"
        (fun response ->
          assert (response.Model.usage.Model.prompt_tokens = Some 11);
          assert (response.Model.usage.Model.completion_tokens = Some 2);
          assert (response.Model.usage.Model.total_tokens = Some 13);
          assert (response.Model.usage.Model.cached_prompt_tokens = Some 4);
          assert (response.Model.usage.Model.cache_creation_tokens = Some 1));
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"hi\"}],\"tool_calls\":null}}]}"
        (fun response ->
          assert (response.Model.text = "hi");
          assert (response.Model.tool_calls = []));
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"\",\"tool_calls\":[{\"id\":\"c1\",\"function\":{\"name\":\"t\",\"arguments\":{\"a\":1}}}]}}]}"
        (fun response ->
          assert (List.length response.Model.tool_calls = 1);
          let call = List.hd response.Model.tool_calls in
          assert (call.Model.id = "c1");
          assert (call.Model.name = "t");
          assert (Yojson.Basic.to_string call.Model.arguments = "{\"a\":1}"));
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"ok\"},\"finish_reason\":\"length\"}]}"
        (fun response -> assert (response.Model.finish_reason = Some "length"));
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"ok\"},\"finish_reason\":null}]}"
        (fun response -> assert (response.Model.finish_reason = None));
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"ok\"},\"finish_reason\":\"\"}]}"
        (fun response -> assert (response.Model.finish_reason = None));
      expect_ok
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}"
        (fun response -> assert (response.Model.finish_reason = None));
      expect_error
        "{\"choices\":[{\"message\":{\"content\":\"ok\"},\"finish_reason\":42}]}"
        "finish_reason must be a string or null")

let test_load_rejects_bad_provider_model () =
  with_temp_dir (fun directory ->
      let path = config_path directory in
      List.iter
        (fun provider_model ->
          expect_load_error path provider_model "model must be written as provider/model")
        [ "local"; "/model"; "provider/"; "" ]);
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "slash-model.json" in
      write path
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"vendor/model\"}]}}}";
      let config =
        ok (Model.load ~path ~provider_model:"local/vendor/model")
      in
      assert (config.Model.provider = "local");
      assert (config.Model.model_id = "vendor/model"))

let test_load_rejects_bad_config_shapes () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "models.json" in
      let check text fragment =
        write path text;
        expect_load_error path "local/model-name" fragment
      in
      expect_load_error (Filename.concat directory "missing.json")
        "local/model-name" (Unix.error_message Unix.ENOENT);
      check "not json" "Invalid token";
      check "{}" "models.json has no providers object";
      check "{\"providers\":[]}" "models.json has no providers object";
      check
        "{\"providers\":{\"other\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"x\"}]}}}"
        "model provider is not present in models.json";
      check
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\"}}}"
        "model provider has no models array";
      check
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"other\"}]}}}"
        "model is not present in the provider configuration";
      check
        "{\"providers\":{\"local\":{\"models\":[{\"id\":\"model-name\"}]}}}"
        "missing string field baseUrl";
      check
        "{\"providers\":{\"local\":{\"baseUrl\":42,\"models\":[{\"id\":\"model-name\"}]}}}"
        "missing string field baseUrl")

let test_validate_base_url_private_ranges () =
  List.iter
    (fun url ->
      match Model.validate_base_url url with
      | Ok () -> ()
      | Error error -> failwith ("validate_base_url rejected " ^ url ^ ": " ^ error))
    [ "http://10.0.0.1/v1"; "http://172.16.0.1/v1"; "http://172.31.255.255/v1";
      "http://192.168.1.1/v1"; "http://127.0.0.1/v1"; "http://[::1]:9/v1" ];
  let expect_url_error url fragment =
    match Model.validate_base_url url with
    | Error error -> assert (contains error fragment)
    | Ok () -> failwith ("validate_base_url accepted " ^ url)
  in
  expect_url_error "ftp://127.0.0.1/v1" "must use http or https";
  expect_url_error "http:///v1" "empty host or userinfo";
  expect_url_error "http://:80/v1" "empty host or userinfo";
  expect_url_error "http://?x/v1" "empty host or userinfo";
  expect_url_error "http://[::1/v1" "unterminated IPv6 host";
  expect_url_error "http://::1/v1" "requires brackets around IPv6 hosts";
  expect_url_error "http://127.0.0.1:0/v1" "invalid port";
  expect_url_error "http://127.0.0.1:65536/v1" "invalid port";
  expect_url_error "http://127.0.0.1:abc/v1" "invalid port";
  expect_url_error "http://127.0.0.1:80:90/v1" "requires brackets around IPv6 hosts";
  expect_url_error "http://[::1]:abc/v1" "invalid port";
  expect_url_error "http://172.32.0.1/v1" "loopback or private-network";
  expect_url_error "http://[::2]/v1" "loopback or private-network"

let test_load_default_ports () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "models.json" in
      let load_with base_url =
        write path
          ("{\"providers\":{\"local\":{\"baseUrl\":\"" ^ base_url
           ^ "\",\"apiKey\":\"local\",\"models\":[{\"id\":\"model-name\"}]}}}");
        ok (Model.load ~path ~provider_model:"local/model-name")
      in
      assert ((load_with "http://127.0.0.1/v1").Model.port = 80);
      assert ((load_with "https://127.0.0.1/v1").Model.port = 443);
      assert ((load_with "https://93.184.216.34/v1").Model.port = 443);
      let config = load_with "http://[::1]:9/v1" in
      assert (config.Model.host = "::1");
      assert (config.Model.port = 9))

let complete_streaming_body body =
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      let response_file = Filename.concat directory "response.sse" in
      write response_file body;
      Unix.putenv "CURL_RESPONSE_FILE" response_file;
      Model.complete_detailed ~on_text_delta:(fun _ -> ()) config ~messages:[] ~tools:[])

let test_stream_ignores_metadata_before_data () =
  let body =
    "event: message\n"
    ^ "id: event-1\n"
    ^ "retry: 1000\n"
    ^ ": keepalive\n"
    ^ "data: {\"choices\":[{\"delta\":{\"content\":\"metadata\"}}]}\n\n"
    ^ "data: [DONE]\n"
  in
  let response = ok (complete_streaming_body body) in
  assert (response.Model.text = "metadata")

let test_stream_joins_multiline_data_events () =
  let body =
    "data: {\"choices\":[{\"delta\":{\n"
    ^ "data: \"content\":\"joined\"}}]}\n\n"
    ^ "data: [DONE]\n"
  in
  let response = ok (complete_streaming_body body) in
  assert (response.Model.text = "joined")

let test_stream_handles_split_chunks () =
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let curl = Filename.concat directory "fake-curl" in
      let pieces =
        [ "da";
          "ta: {\"choices\":[{\"delta\":{\"content\":\"h\xc3";
          "\xa9\"}}]}\r";
          "\n\r\ndata: [DO";
          "NE]\n\n" ]
      in
      let script =
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\n"
        ^ String.concat ""
            (List.mapi
               (fun index piece ->
                 Printf.sprintf "printf '%%s' '%s' %s \"$out\"; sleep 0.1\n"
                   piece (if index = 0 then ">" else ">>"))
               pieces)
      in
      write curl script;
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      let deltas = ref [] in
      let response =
        ok
          (Model.complete_detailed
             ~on_text_delta:(fun delta -> deltas := delta :: !deltas)
             config ~messages:[] ~tools:[])
      in
      assert (response.Model.text = "h\xc3\xa9");
      assert (List.rev !deltas = ["h\xc3\xa9"]))

let test_complete_detailed_parses_streaming_responses () =
  (* Streaming responses are SSE data: chunks. Text deltas accumulate and
     report through on_text_delta; tool call fragments assemble by index. *)
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      let response_file = Filename.concat directory "response.sse" in
      Unix.putenv "CURL_RESPONSE_FILE" response_file;
      let messages =
        [{ Context.role = "user"; content = `String "hello";
           tool_call_id = None; tool_name = None; tool_calls = []; details = None;
           thinking = None }]
      in
      let complete body deltas =
        write response_file body;
        Model.complete_detailed ~on_text_delta:(fun delta -> deltas := delta :: !deltas)
          config ~messages ~tools:[]
      in
      (* The empty fragment after the valid split must not clear the
         arguments_present flag. *)
      let stream_body =
        "data: {\"choices\":[{\"delta\":{\"role\":\"assistant\",\"content\":\"Hel\"}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"content\":\"lo\"}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"call-1\",\"function\":{\"name\":\"shell\",\"arguments\":\"{\\\"command\\\":\"}}]}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"\\\"true\\\"}\"}}]}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{}}]}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}\n\n"
        ^ "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":20,\"completion_tokens\":5,\"total_tokens\":25,\"prompt_tokens_details\":{\"cached_tokens\":7},\"cache_creation_input_tokens\":3}}\n\n"
        ^ "data: [DONE]\n"
      in
      let deltas = ref [] in
      let response = ok (complete stream_body deltas) in
      assert (response.Model.text = "Hello");
      assert (response.Model.finish_reason = Some "tool_calls");
      assert (!deltas = ["lo"; "Hel"]);
      assert (response.Model.tool_calls = [
        { Model.argument_error = None; Model.id = "call-1"; name = "shell";
          arguments = `Assoc ["command", `String "true"] } ]);
      assert (response.Model.usage.Model.prompt_tokens = Some 20);
      assert (response.Model.usage.Model.completion_tokens = Some 5);
      assert (response.Model.usage.Model.total_tokens = Some 25);
      assert (response.Model.usage.Model.cached_prompt_tokens = Some 7);
      assert (response.Model.usage.Model.cache_creation_tokens = Some 3);
      let expect_error body fragment =
        match complete body (ref []) with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("complete_detailed accepted bad streaming response: " ^ body)
      in
      expect_error "data: not json\n" "Invalid token";
      expect_error "data: {\"choices\":[]}\n" "streaming chunk has no choices";
      let malformed_stream =
        "data: {\"choices\":[{\"delta\":{\"content\":\"kept\",\"tool_calls\":[{\"index\":0,\"id\":\"bad\",\"function\":{\"name\":\"t\",\"arguments\":\"not json\"}},{\"index\":1,\"id\":\"good\",\"function\":{\"name\":\"u\",\"arguments\":\"{}\"}}]}}]}\n\n"
        ^ "data: [DONE]\n"
      in
      let response = ok (complete malformed_stream (ref [])) in
      assert (response.Model.text = "kept");
      assert (List.length response.Model.tool_calls = 2);
      let bad = List.nth response.Model.tool_calls 0 in
      let good = List.nth response.Model.tool_calls 1 in
      assert (bad.Model.arguments = `Assoc []);
      (match bad.Model.argument_error with
       | Some error -> assert (contains error "Invalid token")
       | None -> failwith "malformed streamed arguments did not produce an error");
      assert (good.Model.argument_error = None);
      assert (good.Model.arguments = `Assoc []);
      (* The first fragment omits arguments, the second supplies a malformed
         partial string, and the last omits it again. The OR-merge must retain
         the earlier presence flag so this becomes a per-call error. *)
      let malformed_split_stream =
        "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"bad-split\",\"function\":{\"name\":\"t\"}}]}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"{\"}}]}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{}}]}}]}\n\n"
        ^ "data: [DONE]\n"
      in
      let response = ok (complete malformed_split_stream (ref [])) in
      assert (List.length response.Model.tool_calls = 1);
      let bad_split = List.hd response.Model.tool_calls in
      assert (bad_split.Model.id = "bad-split");
      assert (bad_split.Model.arguments = `Assoc []);
      (match bad_split.Model.argument_error with
       | Some _ -> ()
       | None -> failwith "split malformed arguments did not produce an error");
      expect_error
        ("data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"missing\",\"function\":{\"name\":\"t\"}}]}}]}\n\n"
         ^ "data: [DONE]\n")
        "Blank input data";
      let malformed_usage =
        "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":\"bad\"}}\n\n"
        ^ "data: [DONE]\n"
      in
      (match complete malformed_usage (ref []) with
       | Error error -> assert (contains error "non-negative integer")
       | Ok _ -> failwith "malformed provider usage was accepted");
      let inconsistent_total =
        "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":2,\"total_tokens\":99}}\n\n"
        ^ "data: [DONE]\n"
      in
      expect_error inconsistent_total "inconsistent";
      let total_below_prompt =
        "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":10,\"total_tokens\":5}}\n\n"
        ^ "data: [DONE]\n"
      in
      expect_error total_below_prompt "inconsistent";
      let total_below_completion =
        "data: {\"choices\":[],\"usage\":{\"completion_tokens\":20,\"total_tokens\":10}}\n\n"
        ^ "data: [DONE]\n"
      in
      expect_error total_below_completion "inconsistent";
      let excessive_cache =
        "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":2,\"total_tokens\":12,\"prompt_tokens_details\":{\"cached_tokens\":11}}}\n\n"
        ^ "data: [DONE]\n"
      in
      expect_error excessive_cache "exceed";
      let inconsistent_merge =
        "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":50,\"completion_tokens\":10,\"total_tokens\":60}}\n\n"
        ^ "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":100}}\n\n"
        ^ "data: [DONE]\n"
      in
      expect_error inconsistent_merge "inconsistent";
      let null_usage =
        "data: {\"choices\":[],\"usage\":null}\n\n" ^ "data: [DONE]\n"
      in
      let response = ok (complete null_usage (ref [])) in
      assert (response.Model.usage.Model.prompt_tokens = None);
      assert (response.Model.usage.Model.cost = Some Model.unknown_cost_summary);
      let usage_without_choices =
        "data: {\"usage\":{\"input_tokens\":2}}\n\n" ^ "data: [DONE]\n"
      in
      let response = ok (complete usage_without_choices (ref [])) in
      assert (response.Model.usage.Model.prompt_tokens = Some 2);
      expect_error
        "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"name\":\"shell\"}}]}}]}\n"
        "streaming tool call fragment has no index";
      expect_error
        ("data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"name\":\"shell\",\"arguments\":\"{}\"}}]}}]}\n\n"
         ^ "data: [DONE]\n")
        "streamed tool call id and name must be non-empty";
      expect_error
        "data: {\"choices\":[{\"delta\":{\"content\":\"Hel\"}}]}\n"
        "streaming response ended without [DONE]";
      (* Fragments arriving out of index order assemble in index order. *)
      let reordered =
        "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"id\":\"call-2\",\"function\":{\"name\":\"shell\",\"arguments\":\"{}\"}}]}}]}\n\n"
        ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"call-1\",\"function\":{\"name\":\"shell\",\"arguments\":\"{}\"}}]}}]}\n\n"
        ^ "data: [DONE]\n"
      in
      let response = ok (complete reordered (ref [])) in
      assert (List.map (fun call -> call.Model.id) response.Model.tool_calls
              = ["call-1"; "call-2"]);
      expect_error
        ("data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"call-1\",\"function\":{\"name\":\"shell\",\"arguments\":\"{}\"}}]}}]}\n\n"
         ^ "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"id\":\"call-1\",\"function\":{\"name\":\"shell\",\"arguments\":\"{}\"}}]}}]}\n\n"
         ^ "data: [DONE]\n")
        "duplicate tool call id call-1";
      (* A comment line before the first data chunk still counts as a stream. *)
      let commented =
        ": PROCESSING\n"
        ^ "data: {\"choices\":[{\"delta\":{\"content\":\"ok\"}}]}\n\n"
        ^ "data: [DONE]\n"
      in
      let response = ok (complete commented (ref [])) in
      assert (response.Model.text = "ok"))

let test_stream_finish_reason_uses_last_nonempty_value () =
  let body =
    "data: {\"choices\":[{\"delta\":{\"content\":\"partial\"},\"finish_reason\":\"length\"}]}\n\n"
    ^ "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"\"}]}\n\n"
    ^ "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":2}}\n\n"
    ^ "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"max_tokens\"}]}\n\n"
    ^ "data: {\"choices\":[{\"delta\":{},\"finish_reason\":null}]}\n\n"
    ^ "data: [DONE]\n"
  in
  let response = ok (complete_streaming_body body) in
  assert (response.Model.text = "partial");
  assert (response.Model.finish_reason = Some "max_tokens");
  assert (response.Model.usage.Model.prompt_tokens = Some 2)

let test_stream_delivers_first_delta_before_process_exits () =
  with_temp_dir (fun directory ->
      let config =
        ok (Model.load ~path:(config_path directory)
              ~provider_model:"local/model-name")
      in
      let curl = Filename.concat directory "fake-curl" in
      let finished = Filename.concat directory "curl-finished" in
      write curl
        "#!/bin/sh\n\
         out=\n\
         while [ $# -gt 0 ]; do\n\
           case \"$1\" in\n\
             --output) out=$2; shift 2 ;;\n\
             *) shift ;;\n\
           esac\n\
         done\n\
         printf '%s' 'data: {\"choices\":[{\"delta\":{\"content\":\"first\"}}]}\n\n' > \"$out\"\n\
         sleep 1\n\
         printf '%s' 'data: {\"choices\":[{\"delta\":{\"content\":\"second\"}}]}\n\n\
         data: [DONE]\n' >> \"$out\"\n\
         : > \"$CURL_FINISHED\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_FINISHED" finished;
      let deltas = ref [] in
      let response =
        ok
          (Model.complete_detailed
             ~on_text_delta:(fun delta ->
               deltas := (delta, Sys.file_exists finished) :: !deltas)
             config ~messages:[] ~tools:[])
      in
      assert (response.Model.text = "firstsecond");
      let deltas = List.rev !deltas in
      assert (List.map fst deltas = ["first"; "second"]);
      match deltas with
      | ("first", false) :: _ -> ()
      | _ -> failwith "first text delta was delivered only after curl exited")

let install_retry_curl directory =
  let curl = Filename.concat directory "retry-curl" in
  let count_file = Filename.concat directory "retry-count" in
  let call_log = Filename.concat directory "retry-calls" in
  write curl
    "#!/bin/sh\n\
     out=\n\
     while [ $# -gt 0 ]; do\n\
       case \"$1\" in\n\
         --output) out=$2; shift 2 ;;\n\
         *) shift ;;\n\
       esac\n\
     done\n\
     count=0\n\
     if [ -f \"$CURL_COUNT_FILE\" ]; then count=$(cat \"$CURL_COUNT_FILE\"); fi\n\
     count=$((count + 1))\n\
     printf '%s' \"$count\" > \"$CURL_COUNT_FILE\"\n\
     printf '%s\\n' \"$count\" >> \"$CURL_CALL_LOG\"\n\
     if [ \"${CURL_FAIL:-0}\" = \"1\" ]; then\n\
       printf '%s\\n' 'simulated failure' >&2\n\
       exit 22\n\
     fi\n\
     if [ \"$count\" -eq 1 ] && [ \"${CURL_HTTP_TRANSIENT:-0}\" = \"1\" ]; then\n\
       printf '%s\\n' 'curl: (22) The requested URL returned error: 429' >&2\n\
       exit 22\n\
     fi\n\
     if [ \"$count\" -eq 1 ] && [ \"${CURL_PARTIAL_THEN_RESET:-0}\" = \"1\" ]; then\n\
       printf '%s\\n' 'data: {\"choices\":[{\"delta\":{\"content\":\"partial\"}}]}' '' > \"$out\"\n\
       printf '%s\\n' 'simulated connection reset' >&2\n\
       exit 56\n\
     fi\n\
     failures=${CURL_TRANSIENT_FAILURES:-0}\n\
     if [ \"$count\" -le \"$failures\" ]; then\n\
       printf '%s\\n' \"simulated connection reset $count\" >&2\n\
       exit 56\n\
     fi\n\
     if [ -n \"${CURL_RESPONSE_FILE:-}\" ]; then\n\
       cp \"$CURL_RESPONSE_FILE\" \"$out\"\n\
     else\n\
       printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"reply\"}}]}' > \"$out\"\n\
     fi\n";
  Unix.chmod curl 0o755;
  write count_file "0";
  write call_log "";
  Unix.putenv "CURL" curl;
  Unix.putenv "CURL_COUNT_FILE" count_file;
  Unix.putenv "CURL_CALL_LOG" call_log;
  Unix.putenv "CURL_FAIL" "0";
  Unix.putenv "CURL_TRANSIENT_FAILURES" "0";
  Unix.putenv "CURL_HTTP_TRANSIENT" "0";
  Unix.putenv "CURL_PARTIAL_THEN_RESET" "0";
  Unix.putenv "CURL_RESPONSE_FILE" "";
  count_file, call_log

let reset_retry_curl count_file call_log =
  write count_file "0";
  write call_log "";
  Unix.putenv "CURL_FAIL" "0";
  Unix.putenv "CURL_TRANSIENT_FAILURES" "0";
  Unix.putenv "CURL_HTTP_TRANSIENT" "0";
  Unix.putenv "CURL_PARTIAL_THEN_RESET" "0"

let write_retry_response directory =
  let path = Filename.concat directory "retry-response.sse" in
  write path
    ("data: {\"choices\":[{\"delta\":{\"content\":\"reply\"}}]}\n\n"
     ^ "data: [DONE]\n\n");
  Unix.putenv "CURL_RESPONSE_FILE" path

let retry_config directory =
  ok (Model.load ~path:(config_path directory) ~provider_model:"local/model-name")

let test_transient_retries_return_one_reply_and_turn () =
  with_temp_dir (fun directory ->
      let config = retry_config directory in
      let count_file, call_log = install_retry_curl directory in
      write_retry_response directory;
      Unix.putenv "CURL_TRANSIENT_FAILURES" "2";
      let deltas = ref [] in
      let response =
        ok
          (Model.complete_detailed
             ~on_text_delta:(fun delta -> deltas := delta :: !deltas)
             config ~messages:[] ~tools:[])
      in
      assert (response.Model.text = "reply");
      assert (List.rev !deltas = ["reply"]);
      assert (read count_file = "3");
      reset_retry_curl count_file call_log;
      Unix.putenv "CURL_TRANSIENT_FAILURES" "2";
      let session_dir = Filename.concat directory "session" in
      let _ = ok (Store.create ~session_dir ~id:"demo" ~cwd:"/tmp/work") in
      let reply =
        ok
          (Runner.run ~session_dir ~id:"demo" ~provider_model:"local/model-name"
             ~models_path:(config_path directory) ~prompt:"hello")
      in
      assert (reply = "reply");
      assert (read count_file = "3");
      let session = ok (Store.read ~session_dir ~id:"demo") in
      assert (List.length session.Session.entries = 3);
      let messages = ok (Context.messages session) in
      assert (List.map (fun message -> message.Context.role) messages = ["user"; "assistant"]);
      assert
        (ok
           (Boilerplate.Content.text
              (`Assoc ["content", (List.nth messages 1).Context.content]))
         = "reply"))

let test_non_transient_model_failure_is_not_retried () =
  with_temp_dir (fun directory ->
      let config = retry_config directory in
      let count_file, _ = install_retry_curl directory in
      Unix.putenv "CURL_FAIL" "1";
      let attempt_errors = ref [] in
      Model.set_attempt_error_listener (fun message ->
        attempt_errors := message :: !attempt_errors);
      Fun.protect
        ~finally:(fun () -> Model.set_attempt_error_listener (fun _ -> ()))
        (fun () ->
          match Model.complete config ~messages:[] with
          | Error error ->
            assert (error = "model request failed with status 22: simulated failure\n");
            assert (read count_file = "1");
            assert (!attempt_errors = [])
          | Ok _ -> failwith "non-transient model failure was accepted"))

let test_http_429_is_retried () =
  with_temp_dir (fun directory ->
      let config = retry_config directory in
      let count_file, _ = install_retry_curl directory in
      write_retry_response directory;
      Unix.putenv "CURL_HTTP_TRANSIENT" "1";
      let reply = ok (Model.complete config ~messages:[]) in
      assert (reply = "reply");
      assert (read count_file = "2"))

let test_exhausted_transient_model_failures_return_last_error () =
  with_temp_dir (fun directory ->
      let config = retry_config directory in
      let count_file, _ = install_retry_curl directory in
      Unix.putenv "CURL_TRANSIENT_FAILURES" "4";
      let attempt_errors = ref [] in
      Model.set_attempt_error_listener (fun message ->
        attempt_errors := message :: !attempt_errors);
      Fun.protect
        ~finally:(fun () -> Model.set_attempt_error_listener (fun _ -> ()))
        (fun () ->
          match Model.complete config ~messages:[] with
          | Error error ->
            assert
              (error = "model request failed with status 56: simulated connection reset 4\n");
            assert (read count_file = "4");
            assert (List.length !attempt_errors = 3)
          | Ok _ -> failwith "exhausted transient failures were accepted"))

let test_transient_failure_after_partial_delta_is_retried () =
  with_temp_dir (fun directory ->
      let config = retry_config directory in
      let count_file, _ = install_retry_curl directory in
      write_retry_response directory;
      Unix.putenv "CURL_PARTIAL_THEN_RESET" "1";
      let deltas = ref [] in
      let attempt_errors = ref [] in
      Model.set_attempt_error_listener (fun message ->
        attempt_errors := message :: !attempt_errors);
      Fun.protect
        ~finally:(fun () -> Model.set_attempt_error_listener (fun _ -> ()))
        (fun () ->
          let response =
            ok
              (Model.complete_detailed
                 ~on_text_delta:(fun delta -> deltas := delta :: !deltas)
                 config ~messages:[] ~tools:[])
          in
          assert (response.Model.text = "reply");
          assert (List.rev !deltas = ["partial"; "reply"]);
          assert (read count_file = "2");
          match List.rev !attempt_errors with
          | [ message ] ->
            assert (contains message "model request failed with status 56")
          | _ -> failwith "expected one attempt error for the retried partial failure"))

let test_attempt_error_listener_reports_each_retry () =
  with_temp_dir (fun directory ->
      let config = retry_config directory in
      let count_file, _ = install_retry_curl directory in
      write_retry_response directory;
      Unix.putenv "CURL_TRANSIENT_FAILURES" "2";
      let attempt_errors = ref [] in
      Model.set_attempt_error_listener (fun message ->
        attempt_errors := message :: !attempt_errors);
      Fun.protect
        ~finally:(fun () -> Model.set_attempt_error_listener (fun _ -> ()))
        (fun () ->
          let reply = ok (Model.complete config ~messages:[]) in
          assert (reply = "reply");
          assert (read count_file = "3");
          assert (List.length !attempt_errors = 2)))

let test_cancellation_during_model_retry_backoff () =
  with_temp_dir (fun directory ->
      let config = retry_config directory in
      let count_file, _ = install_retry_curl directory in
      Unix.putenv "CURL_TRANSIENT_FAILURES" "4";
      Boilerplate.Cancel.reset_cancel ();
      let previous_handler =
        Sys.signal Sys.sigalrm
          (Sys.Signal_handle (fun _ -> Boilerplate.Cancel.request_cancel ()))
      in
      let timer = { Unix.it_interval = 0.; it_value = 0.1 } in
      ignore (Unix.setitimer Unix.ITIMER_REAL timer);
      let attempt_errors = ref [] in
      Model.set_attempt_error_listener (fun message ->
        attempt_errors := message :: !attempt_errors);
      Fun.protect
        ~finally:(fun () ->
          ignore
            (Unix.setitimer Unix.ITIMER_REAL
               { Unix.it_interval = 0.; it_value = 0. });
          ignore (Sys.signal Sys.sigalrm previous_handler);
          Boilerplate.Cancel.reset_cancel ();
          Model.set_attempt_error_listener (fun _ -> ()))
        (fun () ->
          match Model.complete config ~messages:[] with
          | Error error ->
            assert (error = Boilerplate.Cancel.cancellation_message);
            assert (read count_file = "1");
            assert (!attempt_errors = [])
          | Ok _ -> failwith "cancelled model request was accepted"))

let test_load_capability_preserves_config () =
  with_temp_dir (fun directory ->
      let path = config_path directory in
      let config =
        ok (Model.load ~path ~provider_model:"local/model-name")
      in
      let capability =
        ok (Model.load_capability ~path ~provider_model:"local/model-name")
      in
      assert (capability.Model.config = config))

let test_load_capability_reports_load_errors () =
  with_temp_dir (fun directory ->
      let path = config_path directory in
      (match Model.load_capability ~path ~provider_model:"invalid" with
       | Error error -> assert (contains error "model must be written as provider/model")
       | Ok _ -> failwith "invalid provider/model was accepted");
      let missing = Filename.concat directory "missing.json" in
      match Model.load_capability ~path:missing ~provider_model:"local/model" with
      | Error error -> assert (contains error (Unix.error_message Unix.ENOENT))
      | Ok _ -> failwith "missing configuration was accepted")

let test_capability_matches_direct_completion () =
  with_temp_dir (fun directory ->
      let path = config_path directory in
      let config =
        ok (Model.load ~path ~provider_model:"local/model-name")
      in
      let capability =
        ok (Model.load_capability ~path ~provider_model:"local/model-name")
      in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      let response_path = Filename.concat directory "response.sse" in
      write response_path
        ("data: {\"choices\":[{\"delta\":{\"content\":\"Hel\"}}]}\n\n"
         ^ "data: {\"choices\":[{\"delta\":{\"content\":\"lo\"}}]}\n\n"
         ^ "data: [DONE]\n");
      Unix.putenv "CURL_RESPONSE_FILE" response_path;
      let direct_text = ok (Model.complete config ~messages:[]) in
      let capability_text = ok (capability.Model.complete ~messages:[]) in
      assert (direct_text = "Hello");
      assert (capability_text = direct_text);
      let direct_deltas = ref [] in
      let capability_deltas = ref [] in
      let direct =
        ok
          (Model.complete_detailed
             ~on_text_delta:(fun delta -> direct_deltas := delta :: !direct_deltas)
             config ~messages:[] ~tools:[])
      in
      let via_capability =
        ok
          (capability.Model.complete_detailed
             ~on_text_delta:(fun delta -> capability_deltas := delta :: !capability_deltas)
             ~messages:[] ~tools:[])
      in
      assert (direct = via_capability);
      assert (List.rev !direct_deltas = ["Hel"; "lo"]);
      assert (List.rev !capability_deltas = ["Hel"; "lo"]))

let test_openai_compatible_constructor_is_pure () =
  with_temp_dir (fun directory ->
      let marker = Filename.concat directory "credential-ran" in
      let config =
        { Model.provider = "local"; model_id = "model";
          base_url = "http://invalid.example/v1"; host = "invalid.example";
          port = 80; addresses = []; api_key = Some ("!touch " ^ marker);
          context_window = None; supports_images = false; cost = None }
      in
      let pid = Unix.fork () in
      if pid = 0 then (
        Unix.putenv "CURL" (Filename.concat directory "missing-curl");
        Unix.putenv "BOILERPLATE_MODEL_CONNECT_TIMEOUT" "invalid";
        Unix.putenv "BOILERPLATE_MODEL_TIMEOUT" "invalid";
        let capability = Model.make_openai_compatible config in
        assert (capability.Model.config = config);
        assert (not (Sys.file_exists marker));
        (match capability.Model.complete ~messages:[] with
         | Error error ->
           if error <> "credential command returned an empty key" then failwith error;
           assert (Sys.file_exists marker);
           let no_credential =
             Model.make_openai_compatible { config with Model.api_key = None }
           in
           (match no_credential.Model.complete ~messages:[] with
            | Error timeout_error ->
              if
                not
                  (contains timeout_error
                     "BOILERPLATE_MODEL_CONNECT_TIMEOUT must be a positive integer")
              then failwith timeout_error
            | Ok _ -> failwith "invalid timeout was accepted")
         | Ok _ -> failwith "invalid completion was accepted");
        exit 0)
      else
        let waited, status = Unix.waitpid [] pid in
        assert (waited = pid);
        assert (match status with Unix.WEXITED 0 -> true | _ -> false))

let test_runner_uses_injected_capability () =
  with_temp_dir (fun directory ->
      let config =
        ok
          (Model.load ~path:(config_path directory)
             ~provider_model:"local/model-name")
      in
      let seen_messages = ref [] in
      let capability =
        { Model.config = config;
          complete = (fun ~messages -> seen_messages := messages; Ok "injected reply");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected detailed completion");
          complete_detailed =
            (fun ~on_text_delta ~messages ~tools ->
              ignore (on_text_delta, messages, tools);
              Error "unexpected detailed completion") }
      in
      let session_dir = Filename.concat directory "runner" in
      let _ = ok (Store.create ~session_dir ~id:"demo" ~cwd:"/tmp/work") in
      let reply =
        ok
          (Runner.run_with_capability ~capability ~session_dir ~id:"demo"
             ~prompt:"hello injected")
      in
      assert (reply = "injected reply");
      assert (List.length !seen_messages = 1);
      let message = List.hd !seen_messages in
      assert (message.Context.role = "user");
      assert (message.Context.content = `String "hello injected");
      let session = ok (Store.read ~session_dir ~id:"demo") in
      assert (List.length session.Session.entries = 2))

let test_runner_system_prompt_variant_reaches_model () =
  with_temp_dir (fun directory ->
      let config =
        ok
          (Model.load ~path:(config_path directory)
             ~provider_model:"local/model-name")
      in
      let seen_messages = ref [] in
      let capability =
        { Model.config = config;
          complete =
            (fun ~messages ->
              seen_messages := messages;
              Ok "injected reply");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected detailed completion");
          complete_detailed =
            (fun ~on_text_delta ~messages ~tools ->
              ignore (on_text_delta, messages, tools);
              Error "unexpected detailed completion") }
      in
      let session_dir = Filename.concat directory "runner-system" in
      let _ = ok (Store.create ~session_dir ~id:"demo" ~cwd:"/tmp/work") in
      let reply =
        ok
          (Runner.run_with_capability_with_system_prompt
             ~system_prompt:"runner system marker" ~capability ~session_dir ~id:"demo"
             ~prompt:"hello injected")
      in
      assert (reply = "injected reply");
      assert (List.length !seen_messages = 2);
      let request_messages = !seen_messages in
      assert (List.map (fun message -> message.Context.role) request_messages
              = ["system"; "user"]);
      assert ((List.hd request_messages).Context.content
              = `String "runner system marker");
      let session = ok (Store.read ~session_dir ~id:"demo") in
      let durable = ok (Context.messages session) in
      assert (List.for_all (fun message -> message.Context.role <> "system") durable))

let test_runner_capability_error_does_not_persist_prompt () =
  with_temp_dir (fun directory ->
      let config =
        ok
          (Model.load ~path:(config_path directory)
             ~provider_model:"local/model-name")
      in
      let capability =
        { Model.config = config;
          complete = (fun ~messages -> ignore messages; Error "injected simple failure");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected detailed completion");
          complete_detailed =
            (fun ~on_text_delta ~messages ~tools ->
              ignore (on_text_delta, messages, tools);
              Error "unexpected detailed completion") }
      in
      let session_dir = Filename.concat directory "runner-error" in
      let path = ok (Store.create ~session_dir ~id:"demo" ~cwd:"/tmp/work") in
      let before = read path in
      (match
         Runner.run_with_capability ~capability ~session_dir ~id:"demo" ~prompt:"no persist"
       with
       | Error error ->
         assert (error = "injected simple failure");
         assert (read path = before)
       | Ok _ -> failwith "injected model failure was accepted"))

let test_runner_tool_capability_settles_success () =
  with_temp_dir (fun directory ->
      let models_path = config_path directory in
      let config =
        ok
          (Model.load ~path:models_path ~provider_model:"local/model-name")
      in
      let seen_tools = ref None in
      let capability =
        { Model.config = config;
          complete = (fun ~messages -> ignore messages; Error "unexpected simple completion");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected detailed completion");
          complete_detailed =
            (fun ~on_text_delta ~messages ~tools ->
              ignore messages;
              seen_tools := Some tools;
              on_text_delta "injected delta";
              Ok
                { Model.text = "injected reply"; thinking = None; tool_calls = [];
                  usage = Model.empty_usage; finish_reason = None }) }
      in
      let session_dir = Filename.concat directory "runner-tools" in
      let _ = ok (Store.create ~session_dir ~id:"demo" ~cwd:"/tmp/work") in
      let deltas = ref [] in
      let tool_results = ref [] in
      let run =
        ok
          (Runner.run_tools_with_capability_and_callback ~capability
             ~on_text_delta:(fun delta -> deltas := delta :: !deltas)
             ~on_tool_result:(fun result -> tool_results := result :: !tool_results)
             ~session_dir ~id:"demo"
             ~provider_model:"local/model-name" ~models_path
             ~prompt:"hello tools")
      in
      assert (run.Runner.reply = Some "injected reply");
      assert (run.Runner.error = None);
      assert (run.Runner.tool_results = []);
      assert (List.rev !deltas = ["injected delta"]);
      assert (!tool_results = []);
      assert (match !seen_tools with Some (_ :: _) -> true | _ -> false);
      let session = ok (Store.read ~session_dir ~id:"demo") in
      assert (List.length session.Session.entries = 3))

let test_runner_tool_capability_error_settles_without_persisting () =
  with_temp_dir (fun directory ->
      let models_path = config_path directory in
      let config =
        ok
          (Model.load ~path:models_path ~provider_model:"local/model-name")
      in
      let capability =
        { Model.config = config;
          complete = (fun ~messages -> ignore messages; Error "unexpected simple completion");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "injected detailed failure");
          complete_detailed =
            (fun ~on_text_delta ~messages ~tools ->
              ignore (on_text_delta, messages, tools);
              Error "injected detailed failure") }
      in
      let session_dir = Filename.concat directory "runner-tools-error" in
      let path = ok (Store.create ~session_dir ~id:"demo" ~cwd:"/tmp/work") in
      let before = read path in
      (match
         Runner.run_tools_with_capability_and_callback ~capability
           ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
           ~session_dir ~id:"demo"
           ~provider_model:"local/model-name" ~models_path
           ~prompt:"no tool settlement"
       with
       | Ok run ->
         assert (run.Runner.reply = None);
         assert (run.Runner.error = Some "injected detailed failure");
         assert (run.Runner.tool_results = []);
         assert (read path = before)
       | Error error -> failwith ("injected detailed failure escaped settlement: " ^ error)))

let profile_registry directory =
  let path = Filename.concat directory "profile-models.json" in
  write path
    "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"apiKey\":\"local\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"model-name\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"minimal\":\"low\",\"low\":\"low\",\"medium\":\"high\",\"high\":\"high\",\"xhigh\":\"max\",\"max\":\"max\"}},{\"id\":\"plain\",\"reasoning\":false},{\"id\":\"limited\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":null,\"low\":\"low\",\"medium\":null}}]}}}";
  path

let profile_env =
  "{\"routine\":{\"provider\":\"local\",\"model\":\"model-name\",\"thinking\":\"medium\"}}"

let test_profile_selection_and_request_mapping () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let path = profile_registry directory in
          Unix.putenv "BOILERPLATE_PROFILES" profile_env;
          Unix.putenv "BOILERPLATE_PROFILE" "";
          let loaded =
            ok
              (Model.load_selected ~profile:"routine" ~path
                 ~provider_model:"" ())
          in
          let metadata = loaded.Model.effective.metadata in
          assert (metadata.Model_profile.provider = "local");
          assert (metadata.model_id = "model-name");
          assert (metadata.profile = Some "routine");
          assert (metadata.thinking = "medium");
          let request_log = Filename.concat directory "request.log" in
          let curl = Filename.concat directory "fake-curl" in
          write curl
            "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          Unix.putenv "CURL_REQUEST_LOG" request_log;
          let _ =
            ok (loaded.Model.capability.Model.complete ~messages:[])
          in
          assert (contains (read request_log) "\"reasoning_effort\":\"high\"");
          let off =
            ok
              (Model.load_selected ~profile:"routine"
                 ~thinking:"off" ~path ~provider_model:"" ())
          in
          let _ = ok (off.Model.capability.Model.complete ~messages:[]) in
          assert (contains (read request_log) "\"reasoning_effort\":\"low\"");
          Unix.putenv "BOILERPLATE_PROFILE" "routine";
          let default =
            ok (Model.load_selected ~path ~provider_model:"" ())
          in
          assert (default.Model.effective.metadata.Model_profile.profile = Some "routine");
          let explicit =
            ok
              (Model.load_selected ~profile:"routine" ~path
                 ~provider_model:"local/model-name" ())
          in
          assert (explicit.Model.effective.metadata.Model_profile.profile = None)))

let test_profile_rejections () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let path = profile_registry directory in
          Unix.putenv "BOILERPLATE_PROFILES" profile_env;
          Unix.putenv "BOILERPLATE_PROFILE" "";
          let expect_error fragment result =
            match result with
            | Error error -> assert (contains error fragment)
            | Ok _ -> failwith ("expected profile error: " ^ fragment)
          in
          expect_error "unknown model profile"
            (Model.load_selected ~profile:"missing" ~path ~provider_model:"" ());
          expect_error "unsupported thinking level"
            (Model.load_selected ~thinking:"HIGH" ~path
               ~provider_model:"local/model-name" ());
          expect_error "thinking level medium is unsupported"
            (Model.load_selected ~thinking:"medium" ~path
               ~provider_model:"local/limited" ());
          expect_error "does not support reasoning"
            (Model.load_selected ~thinking:"high" ~path
               ~provider_model:"local/plain" ());
          Unix.putenv "BOILERPLATE_PROFILES"
            "{\"ambiguous\":{\"provider\":\"local/vendor\",\"model\":\"model\",\"thinking\":\"off\"}}";
          expect_error "must not contain a slash"
            (Model.load_selected ~profile:"ambiguous" ~path ~provider_model:"" ());
          Unix.putenv "BOILERPLATE_PROFILES" "not json";
          expect_error "invalid BOILERPLATE_PROFILES"
            (Model.load_selected ~path ~provider_model:"local/model-name" ())))

let test_chat_template_and_fallback_requests () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let path = Filename.concat directory "thinking-models.json" in
          write path
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"compat\":{\"thinkingFormat\":\"chat-template\",\"chatTemplateKwargs\":{\"enable_thinking\":{\"$var\":\"thinking.enabled\"},\"preserve_thinking\":true,\"reasoning_effort\":{\"$var\":\"thinking.effort\"}}},\"models\":[{\"id\":\"model-name\",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"medium\"}}]},\"generic\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"compat\":{\"supportsReasoningEffort\":true},\"models\":[{\"id\":\"reasoning\",\"reasoning\":true}]}}}";
          let request_log = Filename.concat directory "request.log" in
          let curl = Filename.concat directory "fake-curl" in
          write curl
            "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          Unix.putenv "CURL_REQUEST_LOG" request_log;
          Unix.putenv "BOILERPLATE_PROFILES" "";
          let chat =
            ok
              (Model.load_selected ~thinking:"medium" ~path
                 ~provider_model:"local/model-name" ())
          in
          let _ = ok (chat.Model.capability.Model.complete ~messages:[]) in
          assert
            (contains (read request_log)
               "\"chat_template_kwargs\":{\"enable_thinking\":true,\"preserve_thinking\":true,\"reasoning_effort\":\"medium\"}");
          let generic =
            ok
              (Model.load_selected ~thinking:"high" ~path
                 ~provider_model:"generic/reasoning" ())
          in
          let _ = ok (generic.Model.capability.Model.complete ~messages:[]) in
          assert (contains (read request_log) "\"reasoning_effort\":\"high\"");
          let no_effort = Filename.concat directory "no-effort.json" in
          write no_effort
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"compat\":{\"thinkingFormat\":\"chat-template\",\"chatTemplateKwargs\":{\"enable_thinking\":{\"$var\":\"thinking.enabled\"}}},\"models\":[{\"id\":\"model\",\"reasoning\":true}]}}}";
          (match
             Model.load_selected ~thinking:"high" ~path:no_effort
               ~provider_model:"local/model" ()
           with
           | Error error -> assert (contains error "cannot represent")
           | Ok _ -> failwith "unrepresentable thinking level was accepted")))

let test_run_selected_usage_metadata () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let path = profile_registry directory in
          Unix.putenv "BOILERPLATE_PROFILES" profile_env;
          Unix.putenv "BOILERPLATE_PROFILE" "";
          let curl = Filename.concat directory "fake-curl" in
          write curl
            "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          let _ = ok (Store.create ~session_dir:directory ~id:"plain" ~cwd:"/tmp/work") in
          let reply =
            ok
              (Runner.run_selected ~profile:(Some "routine") ~thinking:None
                 ~session_dir:directory ~id:"plain" ~provider_model:"" ~models_path:path
                 ~prompt:"hello")
          in
          assert (reply = "ok");
          let session = ok (Store.read ~session_dir:directory ~id:"plain") in
          let usage =
            List.find (fun entry -> entry.Session.kind = "usage") session.Session.entries
          in
          match Boilerplate.Util.field "model" (Session.json usage) with
          | None -> failwith "plain run usage entry has no model metadata"
          | Some json -> (
            match Model_profile.metadata_of_json json with
            | None -> failwith "plain run model metadata is malformed"
            | Some metadata ->
              assert (metadata.Model_profile.provider = "local");
              assert (metadata.model_id = "model-name");
              assert (metadata.profile = Some "routine");
              assert (metadata.thinking = "medium"))))

let test_chat_template_off_and_compat_validation () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          Unix.putenv "BOILERPLATE_PROFILES" "";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          let request_log = Filename.concat directory "request.log" in
          let curl = Filename.concat directory "fake-curl" in
          write curl
            "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          Unix.putenv "CURL_REQUEST_LOG" request_log;
          let write_registry path kwargs map =
            write path
              ("{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"compat\":{\"thinkingFormat\":\"chat-template\",\"chatTemplateKwargs\":"
               ^ kwargs
               ^ "},\"models\":[{\"id\":\"model\",\"reasoning\":true,\"thinkingLevelMap\":"
               ^ map
               ^ "}]}}}")
          in
          let request_for path thinking =
            let loaded =
              ok
                (Model.load_selected ~thinking:thinking ~path
                   ~provider_model:"local/model" ())
            in
            let _ = ok (loaded.Model.capability.Model.complete ~messages:[]) in
            read request_log
          in
          let standard_kwargs =
            "{\"enable_thinking\":{\"$var\":\"thinking.enabled\"},\"preserve_thinking\":true,\"reasoning_effort\":{\"$var\":\"thinking.effort\"}}"
          in
          let mapped = Filename.concat directory "mapped.json" in
          write_registry mapped standard_kwargs "{\"off\":\"low\",\"medium\":\"medium\"}";
          let request = request_for mapped "off" in
          assert (contains request "\"enable_thinking\":false");
          assert (contains request "\"reasoning_effort\":\"low\"");
          let null_off = Filename.concat directory "null-off.json" in
          write_registry null_off standard_kwargs "{\"off\":null,\"medium\":\"medium\"}";
          let request = request_for null_off "off" in
          assert (contains request "\"enable_thinking\":false");
          assert (not (contains request "\"reasoning_effort\""));
          let omit = Filename.concat directory "omit.json" in
          write_registry omit
            "{\"enable_thinking\":{\"$var\":\"thinking.enabled\"},\"reasoning_effort\":{\"$var\":\"thinking.effort\",\"omitWhenOff\":true}}"
            "{\"off\":\"low\",\"medium\":\"medium\"}";
          let request = request_for omit "off" in
          assert (contains request "\"enable_thinking\":false");
          assert (not (contains request "\"reasoning_effort\""));
          let budget = Filename.concat directory "budget.json" in
          write_registry budget
            "{\"enable_thinking\":{\"$var\":\"thinking.enabled\"},\"reasoning_effort\":{\"$var\":\"thinking.effort\"},\"thinking_budget\":{\"$var\":\"thinking.budget\"}}"
            "{\"off\":\"low\",\"medium\":\"medium\"}";
          (match
             Model.load_selected ~thinking:"medium" ~path:budget
               ~provider_model:"local/model" ()
           with
           | Error error -> assert (contains error "thinking budget")
           | Ok _ -> failwith "thinking.budget was accepted");
          let unknown = Filename.concat directory "unknown.json" in
          write_registry unknown
            "{\"enable_thinking\":{\"$var\":\"thinking.enabled\"},\"reasoning_effort\":{\"$var\":\"thinking.effort\"},\"mystery\":{\"$var\":\"thinking.unknown\"}}"
            "{\"off\":\"low\",\"medium\":\"medium\"}";
          (match
             Model.load_selected ~thinking:"medium" ~path:unknown
               ~provider_model:"local/model" ()
           with
           | Error error -> assert (contains error "unsupported chat template variable")
           | Ok _ -> failwith "unknown chat template variable was accepted");
          let merged = Filename.concat directory "merged.json" in
          write merged
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"compat\":{\"thinkingFormat\":\"chat-template\",\"chatTemplateKwargs\":{\"enable_thinking\":{\"$var\":\"thinking.enabled\"},\"preserve_thinking\":true,\"reasoning_effort\":{\"$var\":\"thinking.effort\"}}},\"models\":[{\"id\":\"model\",\"reasoning\":true,\"compat\":{\"chatTemplateKwargs\":{\"preserve_thinking\":false}},\"thinkingLevelMap\":{\"off\":\"low\",\"medium\":\"medium\"}}]}}}";
          let request = request_for merged "medium" in
          assert (contains request "\"enable_thinking\":true");
          assert (contains request "\"preserve_thinking\":false");
          assert (contains request "\"reasoning_effort\":\"medium\"")))

let test_runner_system_prompt_variants_use_selected_metadata () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let path = profile_registry directory in
          Unix.putenv "BOILERPLATE_PROFILES" profile_env;
          Unix.putenv "BOILERPLATE_PROFILE" "routine";
          let request_log = Filename.concat directory "runner-system-request.json" in
          let curl = Filename.concat directory "runner-system-curl" in
          write curl
            "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          Unix.putenv "CURL_REQUEST_LOG" request_log;
          let chat_dir = Filename.concat directory "chat" in
          let _ = ok (Store.create ~session_dir:chat_dir ~id:"demo" ~cwd:"/tmp/work") in
          let reply =
            ok
              (Runner.run_with_system_prompt ~system_prompt:"legacy chat system"
                 ~session_dir:chat_dir ~id:"demo" ~provider_model:"" ~models_path:path
                 ~prompt:"hello")
          in
          assert (reply = "ok");
          assert (contains (read request_log) "legacy chat system");
          let tools_dir = Filename.concat directory "tools" in
          let _ = ok (Store.create ~session_dir:tools_dir ~id:"demo" ~cwd:"/tmp/work") in
          let run =
            ok
              (Runner.run_tools_with_callback_with_system_prompt
                 ~system_prompt:"legacy tools system" ~on_text_delta:(fun _ -> ())
                 ~on_tool_result:(fun _ -> ()) ~session_dir:tools_dir ~id:"demo"
                 ~provider_model:"" ~models_path:path ~prompt:"go")
          in
          assert (run.Runner.reply = Some "ok");
          assert (contains (read request_log) "legacy tools system");
          let assert_usage session_dir =
            let session = ok (Store.read ~session_dir ~id:"demo") in
            let usage =
              List.find (fun entry -> entry.Session.kind = "usage")
                session.Session.entries
            in
            match Boilerplate.Util.field "model" (Session.json usage) with
            | None -> failwith "system-prompt runner usage has no model metadata"
            | Some json -> (
              match Model_profile.metadata_of_json json with
              | None -> failwith "system-prompt runner metadata is malformed"
              | Some metadata ->
                assert (metadata.Model_profile.profile = Some "routine");
                assert (metadata.thinking = "medium"))
          in
          assert_usage chat_dir;
          assert_usage tools_dir))

let test_profile_name_validation () =
  assert (Model_profile.valid_name "routine");
  assert (Model_profile.valid_name "a-b");
  assert (Model_profile.valid_name (String.make 64 'a'));
  assert (not (Model_profile.valid_name ""));
  assert (not (Model_profile.valid_name "-routine"));
  assert (not (Model_profile.valid_name "routine-"));
  assert (not (Model_profile.valid_name "routine--deep"));
  assert (not (Model_profile.valid_name (String.make 65 'a')));
  assert (not (Model_profile.valid_name "Routine"));
  assert (not (Model_profile.valid_name "under_score"));
  assert (not (Model_profile.valid_name "dot.name"));
  assert (not (Model_profile.valid_name "has space"))

let test_capability_system_prompt_variants_keep_usage_contract () =
  with_temp_dir (fun directory ->
      let path = config_path directory in
      let config =
        ok (Model.load ~path ~provider_model:"local/model-name")
      in
      let received = ref [] in
      let capability : Model.capability =
        { Model.config = config;
          complete =
            (fun ~messages ->
              received := messages;
              Ok "capability chat reply");
          complete_detailed_with_thinking =
            (fun ~on_thinking_delta:_ ~on_text_delta:_ ~messages:_ ~tools:_ ->
              Error "unexpected detailed completion");
          complete_detailed =
            (fun ~on_text_delta ~messages ~tools ->
              ignore tools;
              received := messages;
              on_text_delta "capability delta";
              Ok
                { Model.text = "capability tools reply"; thinking = None;
                  tool_calls = []; usage = Model.empty_usage; finish_reason = None }) }
      in
      let chat_dir = Filename.concat directory "capability-chat" in
      let _ = ok (Store.create ~session_dir:chat_dir ~id:"demo" ~cwd:"/tmp/work") in
      let _ =
        ok
          (Runner.run_with_capability_with_system_prompt
             ~system_prompt:"capability chat system" ~capability ~session_dir:chat_dir
             ~id:"demo" ~prompt:"hello")
      in
      assert ((List.hd !received).Context.content = `String "capability chat system");
      let chat_session = ok (Store.read ~session_dir:chat_dir ~id:"demo") in
      assert
        (not
           (List.exists
              (fun entry -> entry.Session.kind = "usage") chat_session.Session.entries));
      let tools_dir = Filename.concat directory "capability-tools" in
      let _ = ok (Store.create ~session_dir:tools_dir ~id:"demo" ~cwd:"/tmp/work") in
      let run =
        ok
          (Runner.run_tools_with_capabilities_and_callback_with_system_prompt
             ~system_prompt:"capability tools system" ~model_capability:capability
             ~tools:Boilerplate.Tools.default_capability ~on_text_delta:(fun _ -> ())
             ~on_tool_result:(fun _ -> ()) ~session_dir:tools_dir ~id:"demo"
             ~provider_model:"local/model-name" ~models_path:path
             ~prompt:"go")
      in
      assert (run.Runner.reply = Some "capability tools reply");
      assert ((List.hd !received).Context.content = `String "capability tools system");
      let tools_session = ok (Store.read ~session_dir:tools_dir ~id:"demo") in
      let usage =
        List.find (fun entry -> entry.Session.kind = "usage")
          tools_session.Session.entries
      in
      assert (Boilerplate.Util.field "model" (Session.json usage) = None))

let test_pi_compat_and_sampling_fields () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          Unix.putenv "BOILERPLATE_PROFILES" "";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          let path = Filename.concat directory "pi-models.json" in
          write path
            ("{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\","
             ^ "\"compat\":{\"supportsDeveloperRole\":true,\"supportsReasoningEffort\":true},"
             ^ "\"models\":["
             ^ "{\"id\":\"dev\",\"reasoning\":true,\"maxTokens\":2048,"
             ^ "\"compat\":{\"supportsDeveloperRole\":true,\"maxTokensField\":\"max_completion_tokens\",\"supportsUsageInStreaming\":false},"
             ^ "\"samplingParams\":{\"temperature\":0.2,\"top_p\":0.9},"
             ^ "\"samplingParamsByThinkingLevel\":{\"high\":{\"temperature\":0.7,\"top_k\":10,\"reasoning_effort\":\"low\"}}},"
             ^ "{\"id\":\"plain\",\"reasoning\":false,\"maxTokens\":512}"
             ^ "]},"
             ^ "\"deepseek\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"legacy\",\"maxTokens\":123}]}}}");
          let request_log = Filename.concat directory "request.json" in
          let curl = Filename.concat directory "fake-curl" in
          write curl
            "#!/bin/sh\nout=\nrequest=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nrequest=${request#@}\ncp \"$request\" \"$CURL_REQUEST_LOG\"\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          Unix.putenv "CURL_REQUEST_LOG" request_log;
          let message role content =
            { Context.role; content = `String content; tool_call_id = None;
              tool_name = None; tool_calls = []; details = None; thinking = None }
          in
          let loaded =
            ok
              (Model.load_selected ~thinking:"high" ~path
                 ~provider_model:"local/dev" ())
          in
          let _ =
            ok
              (loaded.Model.capability.Model.complete
                 ~messages:[ message "system" "sys"; message "user" "hi" ])
          in
          let request = read request_log in
          assert (contains request "\"role\":\"developer\"");
          assert (not (contains request "\"role\":\"system\""));
          assert (contains request "\"max_completion_tokens\":2048");
          assert (contains request "\"temperature\":0.7");
          assert (contains request "\"top_p\":0.9");
          assert (contains request "\"top_k\":10");
          assert (contains request "\"reasoning_effort\":\"low\"");
          assert (not (contains request "\"reasoning_effort\":\"high\""));
          assert (not (contains request "stream_options"));
          let plain =
            ok
              (Model.load_selected ~thinking:"off" ~path
                 ~provider_model:"local/plain" ())
          in
          let _ =
            ok
              (plain.Model.capability.Model.complete
                 ~messages:[ message "system" "sys" ])
          in
          let request = read request_log in
          assert (contains request "\"role\":\"system\"");
          assert (not (contains request "\"role\":\"developer\""));
          assert (contains request "\"max_completion_tokens\":512");
          assert (not (contains request "\"max_tokens\":"));
          assert (contains request "stream_options");
          let legacy =
            ok
              (Model.load_selected ~thinking:"off" ~path
                 ~provider_model:"deepseek/legacy" ())
          in
          let _ =
            ok
              (legacy.Model.capability.Model.complete
                 ~messages:[ message "user" "hi" ])
          in
          let request = read request_log in
          assert (contains request "\"max_tokens\":123");
          assert (not (contains request "\"max_completion_tokens\":"));
          let override_api = Filename.concat directory "override-api.json" in
          write override_api
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"api\":\"anthropic-messages\",\"models\":[{\"id\":\"model\",\"api\":\"openai-completions\"}]}}}";
          assert
            (match Model.load ~path:override_api ~provider_model:"local/model" with
             | Ok _ -> true
             | Error error -> failwith error);
          let bad_api = Filename.concat directory "bad-api.json" in
          write bad_api
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"api\":\"anthropic-messages\",\"models\":[{\"id\":\"model\"}]}}}";
          assert
            (match
               Model.load ~path:bad_api ~provider_model:"local/model"
             with
             | Error error -> contains error "unsupported"
             | Ok _ -> false);
          let bad_sampling = Filename.concat directory "bad-sampling.json" in
          write bad_sampling
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"model\",\"samplingParams\":[]}]}}}";
          assert
            (match
               Model.load ~path:bad_sampling ~provider_model:"local/model"
             with
             | Error error -> contains error "samplingParams must be an object"
             | Ok _ -> false);
          let bad_field = Filename.concat directory "bad-field.json" in
          write bad_field
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"compat\":{\"maxTokensField\":\"nope\"},\"models\":[{\"id\":\"model\"}]}}}";
          assert
            (match
               Model.load_selected ~path:bad_field
                 ~provider_model:"local/model" ()
             with
             | Error error -> contains error "maxTokensField"
             | Ok _ -> false)))

let test_priced_response_usage () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "priced-models.json" in
      write path
        "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"model\",\"cost\":{\"input\":1,\"output\":2,\"cacheRead\":0.1,\"cacheWrite\":0.5}}]}}}";
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      let response_path = Filename.concat directory "response.json" in
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_RESPONSE_FILE" response_path;
      let complete body =
        write response_path body;
        Model.complete_detailed ~on_text_delta:(fun _ -> ()) config
          ~messages:[] ~tools:[]
      in
      let valid =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,\"prompt_tokens_details\":{\"cached_tokens\":10,\"cache_write_tokens\":5}}}"
      in
      let response = ok (complete valid) in
      let total, subtotal = Model.cost_totals response.Model.usage.Model.cost in
      assert (abs_float (Option.get total -. 0.0001285) < 0.000000001);
      assert (subtotal = total);
      (match response.Model.usage.Model.cost with
       | Some { calls = [_] } -> ()
       | _ -> failwith "priced response did not retain one cost call");
      let conflicting_cache =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,\"prompt_tokens_details\":{\"cached_tokens\":10,\"cache_write_tokens\":5},\"input_tokens_details\":{\"cached_tokens\":11}}}"
      in
      (match complete conflicting_cache with
       | Error error -> assert (contains error "conflicting")
       | Ok _ -> failwith "conflicting cache aliases were accepted");
      let conflicting_miss =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,\"prompt_cache_miss_tokens\":60,\"cache_creation_input_tokens\":5,\"prompt_tokens_details\":{\"cached_tokens\":30}}}"
      in
      (match complete conflicting_miss with
       | Error error -> assert (contains error "cache miss")
       | Ok _ -> failwith "inconsistent cache miss was accepted");
      let excessive_miss =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":2,\"total_tokens\":12,\"prompt_cache_miss_tokens\":11}}"
      in
      (match complete excessive_miss with
       | Error error -> assert (contains error "cache miss")
       | Ok _ -> failwith "excessive cache miss was accepted");
      let expect_unknown body =
        let response = ok (complete body) in
        let total, _ = Model.cost_totals response.Model.usage.Model.cost in
        assert (total = None)
      in
      (match
         complete
           "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,\"prompt_cache_miss_tokens\":10,\"prompt_tokens_details\":{\"cached_tokens\":30}}}"
       with
       | Error error -> assert (contains error "cache miss")
       | Ok _ -> failwith "inconsistent partial cache miss was accepted");
      let response =
        ok
          (complete
             "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,\"prompt_cache_miss_tokens\":10,\"cache_creation_input_tokens\":20}}")
      in
      assert (response.Model.usage.Model.cached_prompt_tokens = Some 70);
      let total, _ = Model.cost_totals response.Model.usage.Model.cost in
      assert (abs_float (Option.get total -. 0.000067) < 0.000000001);
      expect_unknown
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"completion_tokens\":2,\"prompt_cache_miss_tokens\":10,\"cache_creation_input_tokens\":20}}";
      let invalid =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,\"prompt_tokens_details\":{\"cached_tokens\":-1}}}"
      in
      (match complete invalid with
       | Error error -> assert (contains error "non-negative integer")
       | Ok _ -> failwith "negative provider cache count was accepted");
      let inconsistent =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":121}}"
      in
      (match complete inconsistent with
       | Error error -> assert (contains error "inconsistent")
       | Ok _ -> failwith "inconsistent provider total was accepted");
      let missing =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100}}"
      in
      let response = ok (complete missing) in
      let total, _ = Model.cost_totals response.Model.usage.Model.cost in
      assert (total = None);
      let no_cache =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120}}"
      in
      let response = ok (complete no_cache) in
      let total, _ = Model.cost_totals response.Model.usage.Model.cost in
      assert (abs_float (Option.get total -. 0.00014) < 0.000000001);
      let anthropic =
        "{\"choices\":[{\"message\":{\"content\":\"ok\"}}],\"usage\":{\"input_tokens\":20,\"cache_read_input_tokens\":6,\"cache_creation_input_tokens\":8,\"completion_tokens\":5,\"total_tokens\":39}}"
      in
      let response = ok (complete anthropic) in
      assert (response.Model.usage.Model.prompt_tokens = Some 34);
      assert (response.Model.usage.Model.cached_prompt_tokens = Some 6);
      let total, _ = Model.cost_totals response.Model.usage.Model.cost in
      assert (abs_float (Option.get total -. 0.0000346) < 0.000000001);
      let stream =
        "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":50,\"completion_tokens\":10,\"total_tokens\":60}}\n\n"
        ^ "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,\"prompt_tokens_details\":{\"cached_tokens\":10,\"cache_write_tokens\":5}}}\n\n"
        ^ "data: [DONE]\n"
      in
      let response = ok (complete stream) in
      let total, _ = Model.cost_totals response.Model.usage.Model.cost in
      assert (abs_float (Option.get total -. 0.0001285) < 0.000000001);
      (match response.Model.usage.Model.cost with
       | Some { calls = [_] } -> ()
       | _ -> failwith "streaming usage was added rather than replaced"))

let () =
  Test_support.run_tests
    [ test_usage_parsing_and_aggregation;
      test_usage_cache_aliases_and_malformed_fields;
      test_cost_calculation_and_json;
      test_cost_registry_parsing;
      test_load_requires_configured_model;
      test_context_window_parsing;
      test_model_base_url_override;
      test_model_and_runner_use_local_curl_without_exposing_key;
      test_base_url_validation;
      test_credential_command_failures;
      test_credential_key_forms;
      test_complete_detailed_default_curl_and_file_modes;
      test_default_curl_ignores_inherited_timeouts;
      test_complete_detailed_timeouts_and_headers;
      test_complete_detailed_serializes_requests;
      test_complete_detailed_parses_responses;
      test_stream_joins_multiline_data_events;
      test_stream_handles_split_chunks;
      test_stream_ignores_metadata_before_data;
      test_complete_detailed_parses_streaming_responses;
      test_priced_response_usage;
      test_transient_retries_return_one_reply_and_turn;
      test_non_transient_model_failure_is_not_retried;
      test_http_429_is_retried;
      test_exhausted_transient_model_failures_return_last_error;
      test_transient_failure_after_partial_delta_is_retried;
      test_attempt_error_listener_reports_each_retry;
      test_cancellation_during_model_retry_backoff;
      test_stream_finish_reason_uses_last_nonempty_value;
      test_stream_delivers_first_delta_before_process_exits;
      test_load_rejects_bad_provider_model;
      test_load_rejects_bad_config_shapes;
      test_validate_base_url_private_ranges;
      test_load_default_ports;
      test_load_capability_preserves_config;
      test_load_capability_reports_load_errors;
      test_capability_matches_direct_completion;
      test_openai_compatible_constructor_is_pure;
      test_runner_uses_injected_capability;
      test_runner_system_prompt_variant_reaches_model;
      test_capability_system_prompt_variants_keep_usage_contract;
      test_runner_capability_error_does_not_persist_prompt;
      test_runner_tool_capability_settles_success;
      test_runner_tool_capability_error_settles_without_persisting;
      test_profile_selection_and_request_mapping;
      test_profile_rejections;
      test_chat_template_and_fallback_requests;
      test_run_selected_usage_metadata;
      test_runner_system_prompt_variants_use_selected_metadata;
      test_profile_name_validation;
      test_chat_template_off_and_compat_validation;
      test_pi_compat_and_sampling_fields ];
  print_endline "test_model: ok"
