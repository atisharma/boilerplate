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
  let path = Filename.temp_file "ocaml-agent-rerank" "" in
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
      let executable =
        try
          Unix.access candidate [Unix.X_OK];
          true
        with Unix.Unix_error _ -> false
      in
      if executable then candidate else search rest
  in
  search (String.split_on_char ':' path)

let python =
  match Sys.getenv_opt "OCAML_AGENT_PYTHON" with
  | Some value when value <> "" -> value
  | _ -> find_on_path "python3"

let configure_python directory =
  (* Fake rerankers do not need torch. Empty import stubs keep runtime
     validation hermetic while using the configured or discovered Python. *)
  let stubs = Filename.concat directory "python-stubs" in
  Unix.mkdir stubs 0o755;
  write (Filename.concat stubs "torch.py") "";
  write (Filename.concat stubs "transformers.py") "";
  let pythonpath =
    match Sys.getenv_opt "PYTHONPATH" with
    | Some value when value <> "" -> stubs ^ ":" ^ value
    | _ -> stubs
  in
  Unix.putenv "PYTHONPATH" pythonpath;
  Unix.putenv "OCAML_AGENT_PYTHON" python

let result position url score =
  { Rerank.position; title = "title " ^ string_of_int position; url;
    content = "content " ^ string_of_int position; score }

let fake_reranker directory =
  let path = Filename.concat directory "fake_reranker.py" in
  write path
    "#!/usr/bin/env python3\n\
     import json, os, sys, time\n\
     request = json.load(sys.stdin)\n\
     handle = open(os.environ['RERANK_REQUEST_LOG'], 'w')\n\
     json.dump(request, handle)\n\
     handle.close()\n\
     mode = os.environ.get('RERANK_MODE', 'normal')\n\
     if mode == 'fail': sys.exit(3)\n\
     if mode == 'sleep': time.sleep(5)\n\
     scores = [0.1, 0.9, 0.9]\n\
     output = [{'position': result['position'], 'score': scores[result['position']] if result['position'] < len(scores) else 0.5} for result in request['results']]\n\
     if mode == 'missing': output = output[:1]\n\
     if mode == 'duplicate': output.append(output[0])\n\
     json.dump({'scores': output}, sys.stdout)\n";
  Unix.chmod path 0o755;
  path

let configure directory =
  let script = fake_reranker directory in
  let request_log = Filename.concat directory "request.json" in
  Unix.putenv "OCAML_AGENT_RERANK" script;
  configure_python directory;
  Unix.putenv "OCAML_AGENT_RERANK_TIMEOUT" "5";
  Unix.putenv "RERANK_MODE" "normal";
  (* A temp model directory with an empty weights file satisfies
     validate_model_path without any machine-specific model install. *)
  let model_dir = Filename.concat directory "model" in
  Unix.mkdir model_dir 0o755;
  write (Filename.concat model_dir "model.safetensors") "";
  Unix.putenv "OCAML_AGENT_RERANKER_MODEL" model_dir;
  Unix.putenv "RERANK_REQUEST_LOG" request_log;
  request_log

let test_score_order_and_request_shape () =
  with_temp_dir (fun directory ->
      let request_log = configure directory in
      let results = [result 0 "https://a.example" 100.0; result 1 "https://b.example" 0.0; result 2 "https://c.example" 0.0] in
      let ranked = ok (Rerank.rank_with_python ~query:"test" results) in
      assert (List.map (fun result -> result.Rerank.position) ranked = [1; 2; 0]);
      let request = read request_log in
      assert (contains request "title");
      assert (contains request "content");
      assert (not (contains request "url"));
      assert (not (contains request "score")))

let test_empty_results_skip_python () =
  with_temp_dir (fun directory ->
      let request_log = configure directory in
      let ranked = ok (Rerank.rank_with_python ~query:"test" []) in
      assert (ranked = []);
      assert (not (Sys.file_exists request_log)))

let test_reranker_failures () =
  with_temp_dir (fun directory ->
      let _ = configure directory in
      let results = [result 0 "https://a.example" 0.0; result 1 "https://b.example" 0.0] in
      Unix.putenv "RERANK_MODE" "missing";
      (match Rerank.rank_with_python ~query:"test" results with
       | Error _ -> ()
       | Ok _ -> failwith "missing score was accepted");
      Unix.putenv "RERANK_MODE" "duplicate";
      (match Rerank.rank_with_python ~query:"test" results with
       | Error _ -> ()
       | Ok _ -> failwith "duplicate score was accepted");
      Unix.putenv "RERANK_MODE" "fail";
      (match Rerank.rank_with_python ~query:"test" results with
       | Error _ -> ()
       | Ok _ -> failwith "reranker failure was accepted");
      Unix.putenv "OCAML_AGENT_RERANK" "relative-script";
      match Rerank.rank_with_python ~query:"test" results with
      | Error _ -> ()
      | Ok _ -> failwith "relative reranker path was accepted")

let test_noncontiguous_positions () =
  with_temp_dir (fun directory ->
      let _ = configure directory in
      let results =
        [result 0 "https://a.example" 0.0; result 2 "https://b.example" 0.0;
         result 5 "https://c.example" 0.0]
      in
      let ranked = ok (Rerank.rank_with_python ~query:"test" results) in
      let positions = List.map (fun result -> result.Rerank.position) ranked in
      assert (List.sort compare positions = [0; 2; 5]))

let test_timeout_and_model_validation () =
  with_temp_dir (fun directory ->
      let _ = configure directory in
      let results = [result 0 "https://a.example" 0.0; result 1 "https://b.example" 0.0] in
      Unix.putenv "RERANK_MODE" "sleep";
      Unix.putenv "OCAML_AGENT_RERANK_TIMEOUT" "1";
      (match Rerank.rank_with_python ~query:"test" results with
       | Error _ -> ()
       | Ok _ -> failwith "reranker timeout was not enforced");
      Unix.putenv "RERANK_MODE" "normal";
      Unix.putenv "OCAML_AGENT_RERANK_TIMEOUT" "5";
      Unix.putenv "OCAML_AGENT_RERANKER_MODEL" "/nonexistent";
      match Rerank.rank_with_python ~query:"test" results with
      | Error _ -> ()
      | Ok _ -> failwith "invalid model path was accepted")

let hermetic_configure directory =
  (* A temp model directory with an empty weights file satisfies
     validate_model_path without the sol-only model weights. *)
  let script = Filename.concat directory "fake_reranker.py" in
  write script
    "#!/usr/bin/env python3\nimport json, os, sys\nrequest = json.load(sys.stdin)\nmode = os.environ.get('RERANK_MODE', 'normal')\nif mode == 'bad_json': sys.stdout.write('not json'); sys.exit(0)\nif mode == 'no_scores': json.dump({'other': []}, sys.stdout); sys.exit(0)\nif mode == 'non_object': json.dump({'scores': ['x']}, sys.stdout); sys.exit(0)\nif mode == 'negative': json.dump({'scores': [{'position': -1, 'score': 0.5}]}, sys.stdout); sys.exit(0)\nif mode == 'unexpected': json.dump({'scores': [{'position': 99, 'score': 0.5}]}, sys.stdout); sys.exit(0)\nif mode == 'int_score': json.dump({'scores': [{'position': r['position'], 'score': 1} for r in request['results']]}, sys.stdout); sys.exit(0)\njson.dump({'scores': [{'position': r['position'], 'score': 0.1 * r['position']} for r in request['results']]}, sys.stdout)\n";
  Unix.chmod script 0o755;
  Unix.putenv "OCAML_AGENT_RERANK" script;
  configure_python directory;
  Unix.putenv "OCAML_AGENT_RERANK_TIMEOUT" "5";
  Unix.putenv "RERANK_MODE" "normal";
  let model_dir = Filename.concat directory "model" in
  Unix.mkdir model_dir 0o755;
  write (Filename.concat model_dir "model.safetensors") "";
  Unix.putenv "OCAML_AGENT_RERANKER_MODEL" model_dir

let test_dedup_and_int_scores () =
  with_temp_dir (fun directory ->
      hermetic_configure directory;
      let results =
        [result 0 "https://a.example" 0.0; result 1 "https://a.example" 0.0;
         result 2 "https://b.example" 0.0]
      in
      let ranked = ok (Rerank.rank_with_python ~query:"test" results) in
      assert (List.map (fun result -> result.Rerank.position) ranked = [2; 0]);
      Unix.putenv "RERANK_MODE" "int_score";
      let ranked = ok (Rerank.rank_with_python ~query:"test" results) in
      (* Integer scores are accepted; ties break by position. *)
      assert (List.map (fun result -> result.Rerank.position) ranked = [0; 2]))

let test_model_path_validation () =
  with_temp_dir (fun directory ->
      hermetic_configure directory;
      let results = [result 0 "https://a.example" 0.0] in
      let expect_error fragment =
        match Rerank.rank_with_python ~query:"test" results with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("invalid model path accepted: " ^ fragment)
      in
      Unix.putenv "OCAML_AGENT_RERANKER_MODEL" (Filename.concat directory "no-such-model");
      expect_error "reranker model directory does not exist";
      let empty_dir = Filename.concat directory "empty-model" in
      Unix.mkdir empty_dir 0o755;
      Unix.putenv "OCAML_AGENT_RERANKER_MODEL" empty_dir;
      expect_error "reranker model weights are missing";
      (* Relative paths are resolved against the working directory and
         get the same weights check as absolute ones. *)
      let relative_model = Filename.concat directory "relative-model" in
      Unix.mkdir relative_model 0o755;
      Unix.chdir directory;
      Unix.putenv "OCAML_AGENT_RERANKER_MODEL" "relative-model";
      expect_error "reranker model weights are missing";
      write (Filename.concat relative_model "model.safetensors") "";
      assert (match Rerank.rank_with_python ~query:"test" results with Ok _ -> true | Error _ -> false);
      (* Empty and absent values share this fallback. This runtime has no
         Unix.unsetenv, so exercise the empty form explicitly. *)
      Unix.putenv "OCAML_AGENT_RERANKER_MODEL" "";
      expect_error "reranker model directory does not exist: ./models")

let test_score_parsing_errors () =
  with_temp_dir (fun directory ->
      hermetic_configure directory;
      let results = [result 0 "https://a.example" 0.0; result 1 "https://b.example" 0.0] in
      let expect_error mode fragment =
        Unix.putenv "RERANK_MODE" mode;
        match Rerank.rank_with_python ~query:"test" results with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("invalid reranker response accepted: " ^ mode)
      in
      expect_error "bad_json" "Invalid token";
      expect_error "no_scores" "reranker response has no scores array";
      expect_error "non_object" "reranker score entry must be an object";
      expect_error "negative" "reranker returned an invalid position or score";
      expect_error "unexpected" "reranker returned an unexpected position")

let test_required_env_empty () =
  with_temp_dir (fun directory ->
      hermetic_configure directory;
      let results = [result 0 "https://a.example" 0.0] in
      let expect_error fragment =
        match Rerank.rank_with_python ~query:"test" results with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("empty environment value accepted: " ^ fragment)
      in
      let python = Sys.getenv "OCAML_AGENT_PYTHON" in
      Unix.putenv "OCAML_AGENT_PYTHON" "";
      expect_error "OCAML_AGENT_PYTHON must be set";
      Unix.putenv "OCAML_AGENT_PYTHON" python;
      Unix.putenv "OCAML_AGENT_RERANK" "";
      expect_error "OCAML_AGENT_RERANK must be set")

(* Hermetic tests run first so they are exercised even where the
   sol-only reranker model directory is unavailable. *)
let () =
  Test_support.run_tests
    [ test_dedup_and_int_scores;
      test_model_path_validation;
      test_score_parsing_errors;
      test_required_env_empty;
      test_score_order_and_request_shape;
      test_empty_results_skip_python;
      test_reranker_failures;
      test_noncontiguous_positions;
      test_timeout_and_model_validation ];
  print_endline "test_rerank: ok"
