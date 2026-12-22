module Tools = Ocaml_agent.Tools
module Model = Ocaml_agent.Model
module Tool = Ocaml_agent.Tool
module Fetch = Ocaml_agent.Fetch
module Web = Ocaml_agent.Web
module Rerank = Ocaml_agent.Rerank

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-tools" "" in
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

let find_on_path name =
  let path =
    match Sys.getenv_opt "PATH" with
    | Some value -> value
    | None -> "/usr/bin:/bin"
  in
  let rec search = function
    | [] -> failwith ("executable not found on PATH: " ^ name)
    | directory :: rest ->
      let candidate = Filename.concat directory name in
      (try
         Unix.access candidate [Unix.X_OK];
         candidate
       with Unix.Unix_error _ -> search rest)
  in
  search (String.split_on_char ':' path)

let call name arguments = { Model.id = "call"; name; arguments }

let json_field name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let json_list_field name json =
  match json_field name json with
  | Some (`List values) -> values
  | _ -> failwith ("expected JSON array field: " ^ name)

let json_string_field name json =
  match json_field name json with
  | Some (`String value) -> value
  | _ -> failwith ("expected JSON string field: " ^ name)

let result_urls entry =
  List.map (fun result -> json_string_field "url" result)
    (json_list_field "results" entry)

let test_result title url position =
  { Rerank.title; url; content = title ^ " content"; score = 0.0; position }

let test_search ~winner ~providers results =
  { Web.output =
      { Tool.stdout = "search output"; stderr = ""; exit_code = 0; truncated = false };
    has_results = results <> []; result_count = List.length results; results; notes = [];
    search_id = Some "search-id"; winner; providers }

let test_fetch_success url text response_id =
  let detailed =
    { Fetch.output =
        { Tool.stdout = text; stderr = ""; exit_code = 0; truncated = false };
      response_id = Some response_id; text; url }
  in
  { Fetch.url = url; output = Ok detailed }

let test_fetch_failure url error = { Fetch.url = url; output = Error error }

let test_combined_search_details_grouping () =
  with_temp_dir (fun directory ->
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let first_url = "https://93.184.216.34/first" in
      let other_first_url = "https://93.184.216.35/other-first" in
      let second_url = "https://93.184.216.36/second" in
      let first_mwmbl =
        test_search ~winner:(Some "mwmbl") ~providers:["mwmbl"]
          [test_result "First mwmbl" first_url 0]
      in
      let second =
        test_search ~winner:(Some "searxng") ~providers:["searxng"]
          [test_result "Second" second_url 0]
      in
      let first_mojeek =
        test_search ~winner:(Some "mojeek") ~providers:["mojeek"]
          [test_result "First mojeek" other_first_url 1]
      in
      let details =
        Tools.combined_search_details ~query:"first"
          ["first", Ok first_mwmbl; "second", Ok second;
           "first", Ok first_mojeek; "first", Error "provider failed";
           "first", Error "second failure"]
          []
      in
      let queries = json_list_field "queries" details in
      assert (List.length queries = 2);
      let first = List.nth queries 0 in
      let second_entry = List.nth queries 1 in
      assert (json_string_field "query" first = "first");
      assert (json_string_field "query" second_entry = "second");
      assert (json_list_field "providers" first =
                [`String "mojeek"; `String "mwmbl"]);
      assert (json_list_field "providers" second_entry = [`String "searxng"]);
      assert (result_urls first = [first_url; other_first_url]);
      assert (result_urls second_entry = [second_url]);
      assert (json_field "error" first =
                Some (`String "provider failed; second failure"));
      assert (json_field "fetches" first = None);
      assert (json_field "fetches" second_entry = None))

let test_combined_search_details_fetch_attribution () =
  with_temp_dir (fun directory ->
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let first_url = "https://93.184.216.34/first" in
      let second_url = "https://93.184.216.36/second" in
      let first_search =
        test_search ~winner:(Some "mwmbl") ~providers:["mwmbl"]
          [test_result "First" first_url 0]
      in
      let second_search =
        test_search ~winner:(Some "searxng") ~providers:["searxng"]
          [test_result "Second" second_url 0]
      in
      let fetch_items =
        [test_fetch_success first_url "First body" "first-response";
         test_fetch_failure second_url "fetch failed"]
      in
      let details =
        Tools.combined_search_details ~query:"first"
          ["first", Ok first_search; "second", Ok second_search] fetch_items
      in
      let first = List.nth (json_list_field "queries" details) 0 in
      let second = List.nth (json_list_field "queries" details) 1 in
      let first_fetches =
        match json_field "fetches" first with
        | Some value -> value
        | None -> failwith "first query has no fetch details"
      in
      let second_fetches =
        match json_field "fetches" second with
        | Some value -> value
        | None -> failwith "second query has no fetch details"
      in
      let first_urls = json_list_field "urls" first_fetches in
      let second_urls = json_list_field "urls" second_fetches in
      assert (List.length first_urls = 1);
      assert (List.length second_urls = 1);
      assert (json_string_field "url" (List.hd first_urls) = first_url);
      assert (json_string_field "url" (List.hd second_urls) = second_url);
      assert (json_field "error" (List.hd first_urls) = Some `Null);
      assert (json_string_field "error" (List.hd second_urls) = "fetch failed");
      assert (json_field "responseId" second_fetches = Some `Null);
      assert (match json_field "responseId" first_fetches with
              | Some (`String _) -> true | _ -> false);
      assert (match json_field "fetchId" details with
              | Some (`String _) -> true | _ -> false))

let test_file_tools () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      let write_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "write_file"
                   (`Assoc ["path", `String "note.txt"; "content", `String "hello world"]))
        |> ok
      in
      assert (write_result.Tool.exit_code = 0);
      assert (read (Filename.concat workspace "note.txt") = "hello world");
      let read_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String "note.txt"]))
        |> ok
      in
      assert (read_result.Tool.stdout = "hello world");
      let search_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "search_files" (`Assoc ["pattern", `String "hello"]))
        |> ok
      in
      assert (contains search_result.Tool.stdout "note.txt");
      match
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String "../secret"]))
      with
      | Error _ -> ()
      | Ok _ -> failwith "file-tool traversal was accepted")

let test_output_text () =
  let output ~truncated ~stdout ~stderr ~exit_code =
    { Tool.stdout; stderr; exit_code; truncated }
  in
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"out" ~stderr:"" ~exit_code:0)
     = "out");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"" ~stderr:"err" ~exit_code:0)
     = "err");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"out" ~stderr:"err" ~exit_code:0)
     = "out\nerr");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"" ~stderr:"" ~exit_code:7)
     = "[exit 7]");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"out" ~stderr:"" ~exit_code:3)
     = "out\n[exit 3]");
  assert
    (Tools.output_text
       (output ~truncated:true ~stdout:"out" ~stderr:"" ~exit_code:3)
     = "out\n[exit 3]")

let test_path_and_array_validation () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      let expect_error fragment result =
        match result with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("expected Error containing: " ^ fragment)
      in
      let read_file path =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String path]))
      in
      expect_error "tool path must be a non-empty relative path" (read_file "");
      expect_error "tool path must be a non-empty relative path" (read_file "/abs");
      expect_error "tool path contains traversal" (read_file "a/../b");
      expect_error "path must be a string"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "read_file" (`Assoc ["path", `Int 1])));
      (* Non-string elements and non-array JSON are rejected for urls. *)
      expect_error "expected an array of strings"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "[1,2]"])));
      expect_error "expected an array of strings"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "{}"])));
      expect_error "Invalid token"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "not json"]))))

let test_web_search_schema () =
  let schema = Yojson.Basic.to_string Tools.web_search_schema in
  assert (contains schema "queries");
  assert (contains schema "array");
  assert (contains schema "numResults");
  assert (contains schema "minimum");
  assert (contains schema "maximum");
  assert (contains schema "20");
  assert (contains schema "provider");
  assert (contains (Yojson.Basic.to_string Tools.fetch_content_schema) "urls");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "includeContent");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "domainFilter");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "recencyFilter")

let test_default_capability () =
  let { Tools.schemas = capability_schemas;
        execute = capability_execute;
        execute_detailed = capability_execute_detailed;
        output_text = capability_output_text } =
    Tools.default_capability
  in
  assert (capability_schemas = Tools.schemas);
  let outputs =
    [ { Tool.stdout = "out"; stderr = ""; exit_code = 0; truncated = false };
      { Tool.stdout = ""; stderr = "err"; exit_code = 0; truncated = false };
      { Tool.stdout = ""; stderr = ""; exit_code = 7; truncated = false };
      { Tool.stdout = "out"; stderr = "err"; exit_code = 3; truncated = true } ]
  in
  List.iter
    (fun output -> assert (capability_output_text output = Tools.output_text output))
    outputs;
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      let shell_call =
        call "shell" (`Assoc ["command", `String "printf capability"])
      in
      let direct =
        Tools.execute ~session_dir:directory ~id:"demo" ~call:shell_call
      in
      let injected =
        capability_execute ~session_dir:directory ~id:"demo" ~call:shell_call
      in
      assert (injected = direct);
      let direct_detailed =
        Tools.execute_with_models_detailed ~provider_model:"injected/provider"
          ~models_path:"injected-models.json" ~session_dir:directory ~id:"demo"
          ~call:shell_call
      in
      let injected_detailed =
        capability_execute_detailed ~provider_model:"injected/provider"
          ~models_path:"injected-models.json" ~session_dir:directory ~id:"demo"
          ~call:shell_call
      in
      assert (injected_detailed = direct_detailed);
      let unsupported_call = call "unsupported" (`Assoc []) in
      let direct_error =
        Tools.execute ~session_dir:directory ~id:"demo" ~call:unsupported_call
      in
      let injected_error =
        capability_execute ~session_dir:directory ~id:"demo" ~call:unsupported_call
      in
      assert (injected_error = direct_error);
      (match injected_error with
       | Error error -> assert (error = "unsupported tool: unsupported")
       | Ok _ -> failwith "default capability accepted an unsupported tool");
      let direct_detailed_error =
        Tools.execute_with_models_detailed ~provider_model:"injected/provider"
          ~models_path:"injected-models.json" ~session_dir:directory ~id:"demo"
          ~call:unsupported_call
      in
      let injected_detailed_error =
        capability_execute_detailed ~provider_model:"injected/provider"
          ~models_path:"injected-models.json" ~session_dir:directory ~id:"demo"
          ~call:unsupported_call
      in
      assert (injected_detailed_error = direct_detailed_error);
      match injected_detailed_error with
      | Error error -> assert (error = "unsupported tool: unsupported")
      | Ok _ -> failwith "default detailed capability accepted an unsupported tool")

let test_combined_search_details_legacy_duplicate_url () =
  with_temp_dir (fun directory ->
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let shared_url = "https://93.184.216.34/shared" in
      let first =
        test_search ~winner:(Some "mwmbl") ~providers:["mwmbl"]
          [test_result "First" shared_url 0]
      in
      let second =
        test_search ~winner:(Some "searxng") ~providers:["searxng"]
          [test_result "Second" shared_url 0]
      in
      let fetch_items =
        [test_fetch_success shared_url "Shared body" "shared-response"]
      in
      let details =
        Tools.combined_search_details ~query:"first"
          ["first", Ok first; "second", Ok second] fetch_items
      in
      let queries = json_list_field "queries" details in
      let first_entry = List.nth queries 0 in
      let second_entry = List.nth queries 1 in
      let first_fetches =
        match json_field "fetches" first_entry with
        | Some fetches -> fetches
        | None -> failwith "duplicate URL was not attributed to first query"
      in
      let first_urls = json_list_field "urls" first_fetches in
      assert (List.length first_urls = 1);
      assert (json_string_field "url" (List.hd first_urls) = shared_url);
      assert (json_field "fetches" second_entry = None);
      let orphan_url = "https://93.184.216.99/orphan" in
      let orphan =
        test_fetch_success orphan_url "Orphan body" "orphan-response"
      in
      let fallback =
        Tools.combined_search_details ~query:"first"
          ["first", Error "first failed"; "second", Ok second] [orphan]
      in
      let queries = json_list_field "queries" fallback in
      let first_entry = List.nth queries 0 in
      let second_entry = List.nth queries 1 in
      let first_fetches =
        match json_field "fetches" first_entry with
        | Some fetches -> fetches
        | None -> failwith "orphan URL did not fall back to first query"
      in
      let first_urls = json_list_field "urls" first_fetches in
      assert (List.length first_urls = 1);
      assert (json_string_field "url" (List.hd first_urls) = orphan_url);
      assert (json_field "fetches" second_entry = None))

let test_single_search_details_shape () =
  with_temp_dir (fun directory ->
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let stubs = Filename.concat directory "python-stubs" in
      Unix.mkdir stubs 0o755;
      write (Filename.concat stubs "torch.py") "";
      write (Filename.concat stubs "transformers.py") "";
      let python =
        match Sys.getenv_opt "OCAML_AGENT_PYTHON" with
        | Some value when value <> "" -> value
        | _ -> find_on_path "python3"
      in
      let pythonpath =
        match Sys.getenv_opt "PYTHONPATH" with
        | Some value when value <> "" -> stubs ^ ":" ^ value
        | _ -> stubs
      in
      Unix.putenv "PYTHONPATH" pythonpath;
      let reranker = Filename.concat directory "fake_reranker.py" in
      write reranker
        "#!/usr/bin/env python3\nimport json, sys\nrequest = json.load(sys.stdin)\njson.dump({'scores': [{'position': result['position'], 'score': 0.0} for result in request['results']]}, sys.stdout)\n";
      Unix.chmod reranker 0o755;
      Unix.putenv "OCAML_AGENT_RERANK" reranker;
      Unix.putenv "OCAML_AGENT_PYTHON" python;
      let model_dir = Filename.concat directory "model" in
      Unix.mkdir model_dir 0o755;
      write (Filename.concat model_dir "model.safetensors") "";
      Unix.putenv "OCAML_AGENT_RERANKER_MODEL" model_dir;
      Unix.putenv "OCAML_AGENT_RERANK_TIMEOUT" "5";
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nargs=\"$@\"\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncase \"$args\" in\n  *\"/search\"*)\n    printf '%s' '{\"results\":[{\"title\":\"Single\",\"url\":\"https://93.184.216.34\",\"content\":\"Single content\"}]}' > \"$out\" ;;\n  *)\n    printf '%s' '<html><body><p>Single fetch</p></body></html>' > \"$out\" ;;\nesac\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "OCAML_AGENT_SEARCH_URL" "http://127.0.0.1:9/search";
      let _output, metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:(call "web_search"
                      (`Assoc
                         ["query", `String "single"; "provider", `String "searxng";
                          "includeContent", `Bool true])))
      in
      match metadata with
      | None -> failwith "single search has no details"
      | Some details ->
        let top_fields =
          match details with
          | `Assoc fields -> fields
          | _ -> failwith "single search details are not an object"
        in
        assert (List.map fst top_fields = ["responseId"; "fetchId"; "queries"]);
        assert (match json_field "responseId" details with
                | Some (`String _) -> true | _ -> false);
        assert (match json_field "fetchId" details with
                | Some (`String _) -> true | _ -> false);
        let queries = json_list_field "queries" details in
        assert (List.length queries = 1);
        let entry = List.hd queries in
        let entry_fields =
          match entry with
          | `Assoc fields -> fields
          | _ -> failwith "single query details are not an object"
        in
        assert
          (List.map fst entry_fields =
             ["query"; "answer"; "error"; "provider"; "providers"; "results"]);
        assert (json_field "error" entry = Some `Null);
        assert (json_field "fetches" entry = None);
        assert (json_string_field "provider" entry = "searxng");
        assert (result_urls entry = ["https://93.184.216.34"]))

let () =
  test_output_text ();
  test_path_and_array_validation ();
  test_file_tools ();
  test_web_search_schema ();
  test_default_capability ();
  test_combined_search_details_grouping ();
  test_combined_search_details_fetch_attribution ();
  test_combined_search_details_legacy_duplicate_url ();
  test_single_search_details_shape ();
  print_endline "test_tools: ok"
