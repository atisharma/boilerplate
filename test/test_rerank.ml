module Rerank = Boilerplate.Rerank

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-rerank" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel text)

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

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let result position url score =
  { Rerank.position; title = "title " ^ string_of_int position; url;
    content = "content " ^ string_of_int position; score }

type endpoint_fixture = {
  args_log : string;
  request_log : string;
  config_path_log : string;
  request_path_log : string;
  header_log : string;
  config_mode_log : string;
  request_mode_log : string;
}

let configure_endpoint directory ?(url = "http://127.0.0.1:9/rerank") response =
  let response_path = Filename.concat directory "endpoint-response.json" in
  write response_path response;
  let args_log = Filename.concat directory "curl-args.log" in
  let request_log = Filename.concat directory "curl-request.json" in
  let config_path_log = Filename.concat directory "curl-config-path.txt" in
  let request_path_log = Filename.concat directory "curl-request-path.txt" in
  let header_log = Filename.concat directory "curl-header.txt" in
  let config_mode_log = Filename.concat directory "curl-config-mode.txt" in
  let request_mode_log = Filename.concat directory "curl-request-mode.txt" in
  let curl = Filename.concat directory "fake-curl" in
  write curl {|#!/bin/sh
out=
config=
request=
: > "$CURL_ARGS_LOG"
for arg in "$@"; do printf '%s\n' "$arg" >> "$CURL_ARGS_LOG"; done
while [ $# -gt 0 ]; do
  case "$1" in
    --output) out=$2; shift 2 ;;
    --config) config=$2; shift 2 ;;
    --data-binary) request=${2#@}; shift 2 ;;
    *) shift ;;
  esac
done
cp "$request" "$CURL_REQUEST_LOG"
printf '%s\n' "$config" > "$CURL_CONFIG_PATH_LOG"
printf '%s\n' "$request" > "$CURL_REQUEST_PATH_LOG"
stat -c '%a' "$config" > "$CURL_CONFIG_MODE_LOG"
stat -c '%a' "$request" > "$CURL_REQUEST_MODE_LOG"
if grep -F "Authorization: Bearer $RERANK_TEST_SECRET" "$config" >/dev/null 2>&1; then
  printf 'yes\n' > "$CURL_HEADER_LOG"
else
  printf 'no\n' > "$CURL_HEADER_LOG"
fi
case "${RERANK_CURL_MODE:-normal}" in
  fail) printf 'simulated HTTP failure\n' >&2; exit 22 ;;
  timeout) printf 'simulated timeout\n' >&2; exit 28 ;;
  *) cp "$CURL_RESPONSE_FILE" "$out" ;;
esac
|};
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl;
  Unix.putenv "CURL_ARGS_LOG" args_log;
  Unix.putenv "CURL_REQUEST_LOG" request_log;
  Unix.putenv "CURL_CONFIG_PATH_LOG" config_path_log;
  Unix.putenv "CURL_REQUEST_PATH_LOG" request_path_log;
  Unix.putenv "CURL_HEADER_LOG" header_log;
  Unix.putenv "CURL_CONFIG_MODE_LOG" config_mode_log;
  Unix.putenv "CURL_REQUEST_MODE_LOG" request_mode_log;
  Unix.putenv "CURL_RESPONSE_FILE" response_path;
  Unix.putenv "RERANK_TEST_SECRET" "secret-key";
  Unix.putenv "RERANK_CURL_MODE" "normal";
  Unix.putenv "BOILERPLATE_RERANK_URL" url;
  Unix.putenv "BOILERPLATE_RERANK_MODEL" "local-reranker";
  Unix.putenv "BOILERPLATE_RERANK_API_KEY" "secret-key";
  Unix.putenv "BOILERPLATE_RERANK_FORMAT" "";
  Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "5";
  { args_log; request_log; config_path_log; request_path_log;
    header_log; config_mode_log; request_mode_log }

let endpoint_positions ranked =
  List.map (fun result -> result.Rerank.position) ranked

let test_no_endpoint_preserves_order () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      let results =
        [result 5 "https://a.example" 0.0; result 2 "https://a.example" 0.0;
         result 9 "https://b.example" 0.0]
      in
      let ranked = ok (Rerank.rank ~query:"test" results) in
      assert (endpoint_positions ranked = [5; 9]);
      assert (ok (Rerank.rank ~query:"test" []) = []);
      assert (not (Sys.file_exists (Filename.concat directory "anything"))))

let test_cohere_rank_request_and_credentials () =
  with_temp_dir (fun directory ->
      let fixture =
        configure_endpoint directory
          "{\"results\":[{\"index\":0,\"relevance_score\":0.2},{\"index\":1,\"score\":0.9},{\"index\":2,\"relevance_score\":0.9}]}"
      in
      let results =
        [result 0 "https://a.example" 0.0; result 1 "https://b.example" 0.0;
         result 2 "https://c.example" 0.0]
      in
      let ranked = ok (Rerank.rank ~query:"test" results) in
      assert (endpoint_positions ranked = [1; 2; 0]);
      let request = read fixture.request_log in
      (match Yojson.Basic.from_string request with
       | `Assoc fields ->
         assert (List.assoc_opt "model" fields = Some (`String "local-reranker"));
         assert (List.assoc_opt "query" fields = Some (`String "test"));
         assert (List.assoc_opt "top_n" fields = Some (`Int 3));
         assert
           (List.assoc_opt "documents" fields
            = Some
                (`List
                   [`String "title 0\ncontent 0";
                    `String "title 1\ncontent 1";
                    `String "title 2\ncontent 2"]))
       | _ -> failwith "endpoint request is not an object");
      let arguments = read fixture.args_log in
      assert (not (contains arguments "secret-key"));
      assert (contains arguments "--ipv4");
      assert (contains arguments "--resolve");
      assert (contains arguments "127.0.0.1:9:127.0.0.1");
      assert (contains arguments "--max-time");
      assert (contains arguments "--connect-timeout");
      assert (read fixture.header_log = "yes\n");
      assert (read fixture.config_mode_log = "600\n");
      assert (read fixture.request_mode_log = "600\n");
      let config_path = String.trim (read fixture.config_path_log) in
      let request_path = String.trim (read fixture.request_path_log) in
      assert (not (Sys.file_exists config_path));
      assert (not (Sys.file_exists request_path)))

let test_deepinfra_rank_request_and_scores () =
  with_temp_dir (fun directory ->
      let fixture =
        configure_endpoint directory
          ~url:"http://127.0.0.1:9/v1/inference/Qwen/Qwen3-Reranker-4B"
          "{\"scores\":[0.1,0.9,0.5],\"input_tokens\":12}"
      in
      let results =
        [result 0 "https://a.example" 0.0; result 1 "https://b.example" 0.0;
         result 2 "https://c.example" 0.0]
      in
      let ranked = ok (Rerank.rank ~query:"test" results) in
      assert (endpoint_positions ranked = [1; 2; 0]);
      let request = read fixture.request_log in
      (match Yojson.Basic.from_string request with
       | `Assoc fields ->
         assert (List.assoc_opt "queries" fields = Some (`List [`String "test"]));
         assert (List.assoc_opt "model" fields = None);
         assert (List.assoc_opt "top_n" fields = None);
         assert
           (List.assoc_opt "documents" fields
            = Some
                (`List
                   [`String "title 0\ncontent 0";
                    `String "title 1\ncontent 1";
                    `String "title 2\ncontent 2"]))
       | _ -> failwith "deepinfra request is not an object");
      assert (read fixture.header_log = "yes\n"))

let test_data_shape_and_dedup () =
  with_temp_dir (fun directory ->
      let fixture =
        configure_endpoint directory
          "{\"data\":[{\"index\":0,\"score\":1},{\"index\":1,\"relevance_score\":2}]}"
      in
      let results =
        [result 5 "https://a.example" 0.0; result 2 "https://a.example" 0.0;
         result 9 "https://b.example" 0.0]
      in
      let ranked = ok (Rerank.rank ~query:"test" results) in
      assert (endpoint_positions ranked = [9; 5]);
      let request = read fixture.request_log in
      (match Yojson.Basic.from_string request with
       | `Assoc fields ->
         assert (List.assoc_opt "top_n" fields = Some (`Int 2));
         (match List.assoc_opt "documents" fields with
          | Some (`List documents) -> assert (List.length documents = 2)
          | _ -> failwith "endpoint documents are not an array")
       | _ -> failwith "endpoint request is not an object"))

let test_endpoint_response_errors () =
  with_temp_dir (fun directory ->
      let results =
        [result 0 "https://a.example" 0.0; result 1 "https://b.example" 0.0]
      in
      let expect_error response fragment =
        let _ = configure_endpoint directory response in
        match Rerank.rank ~query:"test" results with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("invalid endpoint response was accepted: " ^ fragment)
      in
      expect_error "not json" "malformed JSON";
      expect_error "{\"results\":[]}" "missing scores";
      expect_error
        "{\"results\":[{\"index\":0,\"score\":1},{\"index\":0,\"score\":2}]}"
        "duplicate document index";
      expect_error
        "{\"results\":[{\"index\":0,\"score\":1},{\"index\":2,\"score\":2}]}"
        "out-of-range document index";
      expect_error
        "{\"results\":[{\"index\":0,\"relevance_score\":\"bad\"}]}"
        "invalid relevance score";
      let _ =
        configure_endpoint directory
          ~url:"http://127.0.0.1:9/v1/inference/Qwen/Qwen3-Reranker-4B"
          "{\"scores\":[0.5]}"
      in
      (match Rerank.rank ~query:"test" results with
       | Error error -> assert (contains error "missing scores")
       | Ok _ -> failwith "short deepinfra score array was accepted");
      let _ =
        configure_endpoint directory
          ~url:"http://127.0.0.1:9/v1/inference/Qwen/Qwen3-Reranker-4B"
          "{\"scores\":[0.5,\"bad\"]}"
      in
      match Rerank.rank ~query:"test" results with
      | Error error -> assert (contains error "invalid relevance score")
      | Ok _ -> failwith "invalid deepinfra score was accepted")

let test_endpoint_curl_failures () =
  with_temp_dir (fun directory ->
      let fixture = configure_endpoint directory "{\"results\":[]}" in
      let results = [result 0 "https://a.example" 0.0] in
      Unix.putenv "RERANK_CURL_MODE" "fail";
      (match Rerank.rank ~query:"test" results with
       | Error error -> assert (contains error "HTTP request failed")
       | Ok _ -> failwith "HTTP failure was accepted");
      let config_path = String.trim (read fixture.config_path_log) in
      let request_path = String.trim (read fixture.request_path_log) in
      assert (not (Sys.file_exists config_path));
      assert (not (Sys.file_exists request_path));
      Unix.putenv "RERANK_CURL_MODE" "timeout";
      match Rerank.rank ~query:"test" results with
      | Error error -> assert (contains error "timed out")
      | Ok _ -> failwith "timeout was accepted")

let test_endpoint_rejects_invalid_curl () =
  with_temp_dir (fun directory ->
      let _ = configure_endpoint directory "{\"results\":[{\"index\":0,\"score\":1}]}" in
      Unix.putenv "CURL" "/nonexistent/curl";
      let results = [result 0 "https://a.example" 0.0] in
      match Rerank.rank ~query:"test" results with
      | Error error -> assert (contains error "CURL must be an absolute existing executable")
      | Ok _ -> failwith "invalid endpoint curl was accepted")

let test_endpoint_url_policy () =
  with_temp_dir (fun directory ->
      let results = [result 0 "https://a.example" 0.0] in
      let expect_error url fragment =
        let _ = configure_endpoint directory ~url "{\"results\":[{\"index\":0,\"score\":1}]}" in
        match Rerank.rank ~query:"test" results with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("invalid endpoint URL was accepted: " ^ url)
      in
      expect_error "ftp://127.0.0.1:9/rerank" "http or https";
      expect_error "http://127.0.0.1:9/rerank?x=1" "query or fragment";
      expect_error "http://127.0.0.1:9/rerank#fragment" "query or fragment";
      expect_error "http://127.0.0.1:abc/rerank" "invalid port";
      expect_error "http://[::1]:abc/rerank" "invalid port";
      expect_error "http://::1:9/rerank" "brackets around IPv6";
      expect_error "http://127.0.0.1:9:10/rerank" "brackets around IPv6";
      expect_error "http://:9/rerank" "empty host or userinfo";
      expect_error "http://user@127.0.0.1:9/rerank" "empty host or userinfo";
      expect_error "http://93.184.216.34:9/rerank" "loopback or private";
      let _ =
        configure_endpoint directory
          ~url:"http://127.0.0.1:9/rerank"
          "{\"scores\":[1.0]}"
      in
      Unix.putenv "BOILERPLATE_RERANK_FORMAT" "invalid";
      (match Rerank.rank ~query:"test" results with
       | Error error -> assert (contains error "rerank format must be")
       | Ok _ -> failwith "invalid rerank format was accepted"))

let test_endpoint_https_public () =
  with_temp_dir (fun directory ->
      let _ =
        configure_endpoint directory
          ~url:"https://93.184.216.34:9/v1/inference/Qwen/Qwen3-Reranker-4B"
          "{\"scores\":[1.0]}"
      in
      let results = [result 0 "https://a.example" 0.0] in
      let ranked = ok (Rerank.rank ~query:"test" results) in
      assert (endpoint_positions ranked = [0]))

let test_endpoint_response_size_limit () =
  with_temp_dir (fun directory ->
      let _ = configure_endpoint directory (String.make 1_048_577 'x') in
      let results = [result 0 "https://a.example" 0.0] in
      match Rerank.rank ~query:"test" results with
      | Error error -> assert (contains error "exceeds 1 MiB")
      | Ok _ -> failwith "oversized endpoint response was accepted")

let test_rank_documents_disabled_without_request () =
  with_temp_dir (fun directory ->
      let fixture = configure_endpoint directory "{\"results\":[]}" in
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      (match Rerank.rank_documents ~query:"test" [] with
       | Ok Rerank.Disabled -> ()
       | Ok (Rerank.Ranked _) -> failwith "empty disabled reranker returned scores"
       | Error error -> failwith ("empty disabled reranker failed: " ^ error));
      match Rerank.rank_documents ~query:"test" ["first"; "second"] with
      | Ok Rerank.Disabled ->
        assert (not (Sys.file_exists fixture.args_log));
        assert (not (Sys.file_exists fixture.request_log))
      | Ok (Rerank.Ranked _) -> failwith "disabled reranker returned scores"
      | Error error -> failwith ("disabled reranker failed: " ^ error))

let test_rank_documents_returns_scores_in_input_order () =
  with_temp_dir (fun directory ->
      let _ =
        configure_endpoint directory
          "{\"results\":[{\"index\":2,\"score\":0.1},{\"index\":0,\"score\":0.9},{\"index\":1,\"score\":0.5}]}"
      in
      match Rerank.rank_documents ~query:"test" ["first"; "second"; "third"] with
      | Ok (Rerank.Ranked scores) -> assert (scores = [0.9; 0.5; 0.1])
      | Ok Rerank.Disabled -> failwith "configured reranker was disabled"
      | Error error -> failwith ("reranking failed: " ^ error))

let test_rank_documents_rejects_bad_scores () =
  with_temp_dir (fun directory ->
      let expect_error response fragment =
        let _ = configure_endpoint directory response in
        match Rerank.rank_documents ~query:"test" ["first"; "second"] with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("invalid score response was accepted: " ^ fragment)
      in
      expect_error "{\"results\":[{\"index\":0,\"score\":0.9}]}"
        "missing scores";
      expect_error
        "{\"results\":[{\"index\":0,\"score\":\"bad\"},{\"index\":1,\"score\":0.5}]}"
        "invalid relevance score")

let test_status_disabled () =
  with_temp_dir (fun _directory ->
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      Unix.putenv "BOILERPLATE_RERANK_MODEL" "ignored-model";
      Unix.putenv "BOILERPLATE_RERANK_FORMAT" "invalid-but-disabled";
      Unix.putenv "BOILERPLATE_RERANK_API_KEY" "secret-key";
      Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "";
      let status = Rerank.status_json () in
      assert (field "enabled" status = Some (`Bool false));
      assert (field "validity" status = Some (`String "disabled"));
      assert (field "endpoint" status = None);
      assert (field "effectiveFormat" status = Some `Null);
      assert (field "timeoutSeconds" status = Some (`Int 30));
      assert (field "apiKeyConfigured" status = Some (`Bool true));
      assert (not (contains (Yojson.Basic.to_string status) "secret-key")))

let test_status_valid_local_endpoint_without_http () =
  with_temp_dir (fun directory ->
      let fixture = configure_endpoint directory "{\"results\":[]}" in
      let status = Rerank.status_json () in
      assert (field "enabled" status = Some (`Bool true));
      assert (field "validity" status = Some (`String "valid"));
      assert (field "endpoint" status =
                Some (`String "http://127.0.0.1:9/rerank"));
      assert (field "effectiveFormat" status = Some (`String "cohere"));
      assert (field "timeoutSeconds" status = Some (`Int 5));
      assert (field "apiKeyConfigured" status = Some (`Bool true));
      assert (not (Sys.file_exists fixture.args_log));
      assert (not (contains (Yojson.Basic.to_string status) "secret-key"));
      let _ =
        configure_endpoint directory
          ~url:"http://127.0.0.1:9/v1/inference/local-model"
          "{\"scores\":[]}"
      in
      let status = Rerank.status_json () in
      assert (field "validity" status = Some (`String "valid"));
      assert (field "effectiveFormat" status = Some (`String "deepinfra")))

let test_status_invalid_configuration () =
  with_temp_dir (fun directory ->
      let _ = configure_endpoint directory "{\"results\":[]}" in
      Unix.putenv "BOILERPLATE_RERANK_URL" "ftp://127.0.0.1:9/rerank";
      let status = Rerank.status_json () in
      assert (field "validity" status = Some (`String "invalid"));
      assert (field "endpoint" status = None);
      assert (field "error" status <> Some `Null);
      Unix.putenv "BOILERPLATE_RERANK_URL" "http://127.0.0.1:9/rerank";
      Unix.putenv "BOILERPLATE_RERANK_FORMAT" "invalid";
      let status = Rerank.status_json () in
      assert (field "validity" status = Some (`String "invalid"));
      assert (field "error" status <> Some `Null);
      Unix.putenv "BOILERPLATE_RERANK_FORMAT" "auto";
      Unix.putenv "BOILERPLATE_RERANK_MODEL" "bad\nmodel";
      let status = Rerank.status_json () in
      assert (field "validity" status = Some (`String "invalid")))

let test_status_redacts_endpoint_credentials () =
  with_temp_dir (fun directory ->
      let _ = configure_endpoint directory "{\"results\":[]}" in
      List.iter
        (fun url ->
          Unix.putenv "BOILERPLATE_RERANK_URL" url;
          let status = Rerank.status_json () in
          assert (field "validity" status = Some (`String "invalid"));
          assert (field "endpoint" status = None);
          let text = Yojson.Basic.to_string status in
          assert (not (contains text "secret-key"));
          assert (not (contains text "user:secret")))
        [ "http://127.0.0.1:9/rerank?key=secret-key";
          "http://user:secret@127.0.0.1:9/rerank" ])

let test_status_disabled_reports_configuration_errors () =
  with_temp_dir (fun directory ->
      let _ = configure_endpoint directory "{\"results\":[]}" in
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "invalid";
      let status = Rerank.status_json () in
      assert (field "validity" status = Some (`String "disabled"));
      assert (field "error" status <> Some `Null);
      Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "30";
      Unix.putenv "BOILERPLATE_RERANK_MODEL" "bad\nmodel";
      let status = Rerank.status_json () in
      assert (field "validity" status = Some (`String "disabled"));
      assert (field "error" status <> Some `Null))

let () =
  Test_support.run_tests
    [ test_no_endpoint_preserves_order;
      test_rank_documents_disabled_without_request;
      test_rank_documents_returns_scores_in_input_order;
      test_rank_documents_rejects_bad_scores;
      test_cohere_rank_request_and_credentials;
      test_deepinfra_rank_request_and_scores;
      test_data_shape_and_dedup;
      test_endpoint_response_errors;
      test_endpoint_curl_failures;
      test_endpoint_rejects_invalid_curl;
      test_endpoint_url_policy;
      test_endpoint_https_public;
      test_endpoint_response_size_limit;
      test_status_disabled;
      test_status_valid_local_endpoint_without_http;
      test_status_invalid_configuration;
      test_status_redacts_endpoint_credentials;
      test_status_disabled_reports_configuration_errors ];
  print_endline "test_rerank: ok"
