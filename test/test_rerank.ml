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

let result position url score =
  { Rerank.position; title = "title " ^ string_of_int position; url;
    content = "content " ^ string_of_int position; score }

let fake_reranker directory =
  let path = Filename.concat directory "fake_reranker.py" in
  write path
    "#!/pi/venvs/omnivoice/bin/python\n\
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
  Unix.putenv "OCAML_AGENT_PYTHON" "/pi/venvs/omnivoice/bin/python";
  Unix.putenv "OCAML_AGENT_RERANK_TIMEOUT" "5";
  Unix.putenv "RERANK_MODE" "normal";
  Unix.putenv "OCAML_AGENT_RERANKER_MODEL" "/srv/models/cross-encoder/ms-marco-MiniLM-L6-v2";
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

let () =
  test_score_order_and_request_shape ();
  test_empty_results_skip_python ();
  test_reranker_failures ();
  test_noncontiguous_positions ();
  test_timeout_and_model_validation ();
  print_endline "test_rerank: ok"
