module Web = Boilerplate.Web
module Search_store = Boilerplate.Search_store
module Fetch = Boilerplate.Fetch
module Tools = Boilerplate.Tools
module Model = Boilerplate.Model
module Tool = Boilerplate.Tool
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
  let path = Filename.temp_file "boilerplate-web" "" in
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

let occurrences text fragment =
  let length = String.length fragment in
  let rec loop index count =
    if index + length > String.length text then count
    else if String.sub text index length = fragment then loop (index + 1) (count + 1)
    else loop (index + 1) count
  in
  loop 0 0

let index_of text fragment =
  let length = String.length fragment in
  let rec loop index =
    if index + length > String.length text then -1
    else if String.sub text index length = fragment then index
    else loop (index + 1)
  in
  loop 0

let search_id_of text =
  let prefix = "Search ID: " in
  let length = String.length prefix in
  List.find_map
    (fun line ->
      if String.length line >= length && String.sub line 0 length = prefix then
        Some (String.sub line length (String.length line - length))
      else None)
    (List.rev (String.split_on_char '\n' text))

let response_id_of_details = function
  | `Assoc fields -> (
    match List.assoc_opt "responseId" fields with
    | Some (`String id) -> Some id
    | _ -> None)
  | _ -> None

let fetch_retained directory id fields =
  Tools.execute ~session_dir:directory ~id:"demo"
    ~call:{ Model.argument_error = None; Model.id = "retained-search"; name = "fetch_content";
            arguments = `Assoc (("responseId", `String id) :: fields) }

let assert_retained_handle directory output =
  match search_id_of output.Tool.stdout with
  | Some id ->
    let cached = ok (Search_store.load_search ~id) in
    let retained = ok (fetch_retained directory id []) in
    assert (retained.Tool.stdout = cached)
  | None -> failwith "truncated search output has no retained handle"

let cache_ids directory =
  let cache = Filename.concat directory "cache" in
  if not (Sys.file_exists cache) then []
  else
    Sys.readdir cache
    |> Array.to_list
    |> List.filter (fun name -> Filename.check_suffix name ".json")
    |> List.map (fun name -> Filename.chop_suffix name ".json")

let assert_all_retained_handles directory output ids =
  assert (List.length ids = 2);
  let lines = String.split_on_char '\n' output.Tool.stdout in
  List.iter
    (fun id ->
      assert (List.mem ("Search ID: " ^ id) lines);
      let cached = ok (Search_store.load_search ~id) in
      let retained = ok (fetch_retained directory id []) in
      assert (retained.Tool.stdout = cached))
    ids

let test_web_search () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      Unix.putenv "KAGI_API_KEY" "test-key";
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" "";
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND_TIMEOUT" "";
      Unix.putenv "MOJEEK_API_KEY" "test-key";
      let response = Filename.concat directory "response.json" in
      write response
        "{\"results\":[{\"title\":\"Example\",\"url\":\"https://93.184.216.34\",\"content\":\"Example content\"}]}";
      let html_response = Filename.concat directory "response.html" in
      write html_response "<html><body><h1>Fetched page</h1><p>Fetch body</p></body></html>";
      let args_log = Filename.concat directory "args.log" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nargs=\"$@\"\nif [ -n \"${CURL_DELAY:-}\" ]; then sleep \"$CURL_DELAY\"; fi\nconfig=\n: > \"$CURL_ARGS_LOG\"\nfor arg in \"$@\"; do printf '%s\\n' \"$arg\" >> \"$CURL_ARGS_LOG\"; done\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --config) config=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nif printf '%s' \"$args\" | grep -q 'mwmbl.org'; then\n  if [ -n \"${CURL_MWMBL_RESPONSE_FILE:-}\" ]; then\n    cp \"$CURL_MWMBL_RESPONSE_FILE\" \"$out\"\n  else\n    printf '%s' '{\"results\":[]}' > \"$out\"\n  fi\nelif printf '%s' \"$args\" | grep -q 'kagi.com'; then\n  if [ -n \"${CURL_KAGI_RESPONSE_FILE:-}\" ]; then\n    cp \"$CURL_KAGI_RESPONSE_FILE\" \"$out\"\n  else\n    printf '%s' '{\"data\":{\"search\":[]}}' > \"$out\"\n  fi\nelif [ -n \"$config\" ] && grep -q 'mojeek.com' \"$config\"; then\n  if [ -n \"${CURL_MOJEEK_RESPONSE_FILE:-}\" ]; then\n    cp \"$CURL_MOJEEK_RESPONSE_FILE\" \"$out\"\n  else\n    printf '%s' '{\"response\":{\"results\":[]}}' > \"$out\"\n  fi\nelif printf '%s' \"$args\" | grep -q '93.184.216.34'; then\n  cp \"$CURL_HTML_RESPONSE_FILE\" \"$out\"\nelse\n  cp \"$CURL_RESPONSE_FILE\" \"$out\"\nfi\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_ARGS_LOG" args_log;
      Unix.putenv "CURL_RESPONSE_FILE" response;
      Unix.putenv "CURL_HTML_RESPONSE_FILE" html_response;
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9";
      let output = ok (Web.execute ~query:"test query") in
      assert (contains output.Tool.stdout "Example");
      assert (contains output.Tool.stdout "https://93.184.216.34");
      assert (contains output.Tool.stdout "Example content");
      assert (contains output.Tool.stdout "Search ID:");
      (match search_id_of output.Tool.stdout with
       | Some id ->
         let cached = ok (Search_store.load_search ~id) in
         let retained = ok (fetch_retained directory id []) in
         assert (retained.Tool.stdout = cached);
         let page = ok (fetch_retained directory id ["offset", `Int 5; "limit", `Int 20]) in
         assert
           (page.Tool.stdout =
            Search_store.slice ~text:cached ~offset:5 ~limit:(Some 20))
       | None -> failwith "search result has no search ID");
      assert (contains output.Tool.stdout "Engine notes: mwmbl: no results");
      assert (contains output.Tool.stdout "mojeek: no results");
      assert (contains output.Tool.stdout "kagi: no results");
      assert (contains output.Tool.stdout "command: not configured");
      let recency =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "recency"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query";
                               "provider", `String "searxng";
                               "recencyFilter", `String "week"] })
      in
      assert (contains recency.Tool.stdout "Example");
      assert (contains (read args_log) "time_range=week");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "recency-auto"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "test query"; "recencyFilter", `String "day"] }
       with
       | Error error -> assert (contains error "requires provider=searxng")
       | Ok _ -> failwith "automatic recency search was accepted");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "recency-invalid"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "test query";
                             "provider", `String "searxng";
                             "recencyFilter", `String "hour"] }
       with
       | Error _ -> ()
       | Ok _ -> failwith "invalid recency filter was accepted");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "recency-unknown-provider"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "test query";
                             "provider", `String "bogus";
                             "recencyFilter", `String "day"] }
       with
       | Error error -> assert (contains error "unknown search provider")
       | Ok _ -> failwith "unknown provider was accepted");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "recency-other-provider"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "test query";
                             "provider", `String "mwmbl";
                             "recencyFilter", `String "day"] }
       with
       | Error error -> assert (contains error "not supported by this provider")
       | Ok _ -> failwith "unsupported recency provider was accepted");
      let recency_fanout =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "recency-fanout"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query";
                               "provider", `List [`String "searxng"; `String "mwmbl"];
                               "recencyFilter", `String "week"] })
      in
      assert (contains recency_fanout.Tool.stdout "Provider: searxng");
      assert (contains recency_fanout.Tool.stdout "Provider: mwmbl");
      assert (contains recency_fanout.Tool.stderr "not supported by this provider");
      let domain_response = Filename.concat directory "domain-response.json" in
      write domain_response
        "{\"results\":[{\"title\":\"Example\",\"url\":\"https://example.com\",\"content\":\"example\"},{\"title\":\"Subdomain\",\"url\":\"https://sub.example.com\",\"content\":\"sub\"},{\"title\":\"Other\",\"url\":\"https://other.org\",\"content\":\"other\"}]}";
      Unix.putenv "CURL_RESPONSE_FILE" domain_response;
      let included =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "domain-include"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query";
                               "domainFilter", `List [`String "example.com"]] })
      in
      assert (contains included.Tool.stdout "Example");
      assert (contains included.Tool.stdout "Subdomain");
      assert (not (contains included.Tool.stdout "Other"));
      assert (contains (read args_log) "site:example.com");
      let excluded =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "domain-exclude"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query";
                               "domainFilter", `String "[\"-example.com\"]"] })
      in
      assert (contains excluded.Tool.stdout "Other");
      assert (not (contains excluded.Tool.stdout "Example"));
      assert (not (contains excluded.Tool.stdout "Subdomain"));
      assert (contains (read args_log) "-site:example.com");
      let off_domain = Filename.concat directory "off-domain-response.json" in
      write off_domain
        "{\"results\":[{\"title\":\"Off-domain\",\"url\":\"https://mwmbl.example\",\"content\":\"off\"}]}";
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" off_domain;
      let fallback =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "domain-fallback"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query";
                               "domainFilter", `List [`String "example.com"]] })
      in
      assert (contains fallback.Tool.stdout "Example");
      assert (contains fallback.Tool.stdout "mwmbl: no results");
      assert (not (contains fallback.Tool.stdout "Off-domain"));
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      Unix.putenv "CURL_RESPONSE_FILE" response;
      let with_content =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "with-content"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query"; "includeContent", `Bool true] })
      in
      assert (contains with_content.Tool.stdout "Content for https://93.184.216.34");
      assert (contains with_content.Tool.stdout "Fetch body");
      assert (not (contains with_content.Tool.stdout "Query: test query"));
      let detailed_content_output, detailed_content_metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "detailed-content"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query"; "includeContent", `Bool true] })
      in
      assert (contains detailed_content_output.Tool.stdout "Fetch body");
      (match detailed_content_metadata with
       | Some metadata ->
         let metadata = Yojson.Basic.to_string metadata in
         assert (contains metadata "\"fetchId\":\"");
         assert (not (contains metadata "\"fetchId\":null"))
       | None -> failwith "detailed content result has no metadata");
      let mwmbl_response = Filename.concat directory "mwmbl-response.json" in
      write mwmbl_response
        "{\"results\":[{\"title\":\"Mwmbl result\",\"url\":\"https://mwmbl.example\",\"content\":\"primary\"}]}";
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" mwmbl_response;
      let primary = ok (Web.execute ~query:"test query") in
      assert (contains primary.Tool.stdout "Mwmbl result");
      assert (not (contains primary.Tool.stdout "Engine notes: mwmbl: no results"));
      let detailed = ok (Web.execute_detailed ~query:"test query") in
      let details = Yojson.Basic.to_string (Web.search_details ~query:"test query" detailed) in
      assert (contains details "\"responseId\"");
      assert (contains details "\"fetchId\":null");
      assert (contains details "\"mwmbl\"");
      assert (contains details "Mwmbl result");
      let detailed_output, detailed_metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "detailed-tools"; name = "web_search";
                     arguments = `Assoc ["query", `String "test query"] })
      in
      assert (contains detailed_output.Tool.stdout "Mwmbl result");
      (match detailed_metadata with
       | Some metadata ->
         let metadata = Yojson.Basic.to_string metadata in
         assert (contains metadata "\"responseId\"");
         assert (contains metadata "\"mwmbl\"")
       | None -> failwith "detailed tools result has no metadata");
      let fetch_result = ok (Fetch.execute_detailed ~url:"https://93.184.216.34") in
      let fetch_items =
        [{ Fetch.url = "https://93.184.216.34"; output = Ok fetch_result }]
      in
      let combined =
        Yojson.Basic.to_string
          (Tools.combined_search_details ~query:"combined" ["test query", Ok detailed]
             fetch_items)
      in
      assert (contains combined "\"responseId\":\"");
      assert (not (contains combined "\"responseId\":null"));
      assert (contains combined "\"fetchId\":\"");
      assert (not (contains combined "\"fetchId\":null"));
      assert (contains combined "Mwmbl result");
      let combined_error =
        Yojson.Basic.to_string
          (Tools.combined_search_details ~query:"combined" ["bad query", Error "failed"] [])
      in
      assert (contains combined_error "\"error\":\"failed\"");
      let empty_with_providers : Web.search_output =
        { output = { Tool.stdout = ""; stderr = ""; exit_code = 0; truncated = false };
          has_results = false; result_count = 0; results = []; notes = [];
          search_id = None; winner = Some "all";
          providers = ["mojeek"; "searxng"] }
      in
      let duplicate =
        Yojson.Basic.to_string
          (Tools.combined_search_details ~query:"combined"
             ["q1", Ok detailed; "q2", Ok empty_with_providers; "q1", Error "failed"] [])
      in
      assert (occurrences duplicate "\"query\":\"q1\"" = 1);
      assert (contains duplicate "\"error\":\"failed\"");
      assert (contains duplicate "\"mojeek\"");
      assert (contains duplicate "\"searxng\"");
      assert (index_of duplicate "\"query\":\"q1\""
              < index_of duplicate "\"query\":\"q2\"");
      let stats = read (Filename.concat directory "stats.jsonl") in
      assert (contains stats "\"winner\":\"mwmbl\"");
      assert (contains stats "\"engine\":\"mwmbl\"");
      assert (contains stats "\"results\":1");
      assert (contains stats "\"ms\":");
      assert (not (contains stats "test query"));
      let delayed_stats = Filename.concat directory "delayed-stats.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" delayed_stats;
      Unix.putenv "CURL_DELAY" "0.05";
      let _ = ok (Web.execute ~query:"test query") in
      let delayed = read delayed_stats in
      assert (not (contains delayed "\"ms\":0"));
      Unix.putenv "CURL_DELAY" "";
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let selected =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "selected"; name = "web_search";
                     arguments =
                       `Assoc
                         ["query", `String "test query"; "provider", `String "mwmbl";
                          "numResults", `Int 1] })
      in
      assert (contains selected.Tool.stdout "Mwmbl result");
      assert (not (contains selected.Tool.stdout "mojeek: no results"));
      let selected_many =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "selected-many"; name = "web_search";
                     arguments =
                       `Assoc
                         ["queries",
                          `List [`String "first query"; `String "second query"];
                          "provider", `String "mwmbl"] })
      in
      assert (contains selected_many.Tool.stdout "Query: first query");
      assert (contains selected_many.Tool.stdout "Query: second query");
      assert (contains selected_many.Tool.stdout "Mwmbl result");
      let provider_stats = read (Filename.concat directory "stats.jsonl") in
      assert (contains provider_stats "\"mode\":\"provider\"");
      let fanned_out =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "fanned-out"; name = "web_search";
                     arguments =
                       `Assoc
                         ["query", `String "test query";
                          "provider", `List [`String "mwmbl"; `String "searxng"]] })
      in
      assert (contains fanned_out.Tool.stdout "Provider: mwmbl");
      assert (contains fanned_out.Tool.stdout "Provider: searxng");
      assert (contains fanned_out.Tool.stdout "Mwmbl result");
      assert (contains fanned_out.Tool.stdout "Example");
      let fanned_detailed_output, fanned_detailed_metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "fanned-detailed"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query";
                               "provider", `List [`String "mwmbl"; `String "searxng"]] })
      in
      assert (contains fanned_detailed_output.Tool.stdout "Provider: mwmbl");
      assert (contains fanned_detailed_output.Tool.stdout "Provider: searxng");
      (match fanned_detailed_metadata with
       | Some metadata ->
         let metadata = Yojson.Basic.to_string metadata in
         assert (contains metadata "\"mwmbl\"");
         assert (contains metadata "\"searxng\"");
         assert (contains metadata "\"providers\"");
         assert (not (contains metadata "\"responseId\":null"))
       | None -> failwith "provider detailed result has no metadata");
      let fanned_many =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "fanned-many"; name = "web_search";
                     arguments =
                       `Assoc
                         ["queries", `List [`String "first query"; `String "second query"];
                          "provider", `List [`String "mwmbl"; `String "searxng"]] })
      in
      assert (contains fanned_many.Tool.stdout "Query: first query");
      assert (contains fanned_many.Tool.stdout "Query: second query");
      assert (contains fanned_many.Tool.stdout "Provider: mwmbl");
      assert (contains fanned_many.Tool.stdout "Provider: searxng");
      let string_queries =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "string-queries"; name = "web_search";
                     arguments =
                       `Assoc
                         ["queries", `String "[\"first query\",\"second query\"]";
                          "provider", `String "mwmbl,searxng"] })
      in
      assert (contains string_queries.Tool.stdout "Query: first query");
      assert (contains string_queries.Tool.stdout "Query: second query");
      assert (contains string_queries.Tool.stdout "Provider: mwmbl");
      assert (contains string_queries.Tool.stdout "Provider: searxng");
      let string_query =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "string-query"; name = "web_search";
                     arguments =
                       `Assoc
                         ["query", `String "[\"first query\",\"second query\"]";
                          "provider", `String "[\"mwmbl\",\"searxng\"]"] })
      in
      assert (contains string_query.Tool.stdout "Query: first query");
      assert (contains string_query.Tool.stdout "Query: second query");
      assert (contains string_query.Tool.stdout "Provider: mwmbl");
      assert (contains string_query.Tool.stdout "Provider: searxng");
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      let content_many =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "content-multi-query"; name = "web_search";
                     arguments =
                       `Assoc
                         ["queries", `List [`String "first query"; `String "second query"];
                          "includeContent", `Bool true] })
      in
      assert (contains content_many.Tool.stdout "Query: first query");
      assert (contains content_many.Tool.stdout "Query: second query");
      assert (contains content_many.Tool.stdout "Fetch body");
      let content_providers =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "content-provider-array"; name = "web_search";
                     arguments =
                       `Assoc
                         ["query", `String "x";
                          "provider", `List [`String "mwmbl"; `String "searxng"];
                          "includeContent", `Bool true] })
      in
      assert (contains content_providers.Tool.stdout "Provider: mwmbl");
      assert (contains content_providers.Tool.stdout "Provider: searxng");
      assert (contains content_providers.Tool.stdout "Fetch body");
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" mwmbl_response;
      let content_provider_detailed_output, content_provider_detailed_metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "content-provider-detailed"; name = "web_search";
                     arguments =
                       `Assoc
                         ["query", `String "x";
                          "provider", `List [`String "mwmbl"; `String "searxng"];
                          "includeContent", `Bool true] })
      in
      assert (contains content_provider_detailed_output.Tool.stdout "Provider: mwmbl");
      assert (contains content_provider_detailed_output.Tool.stdout "Provider: searxng");
      assert (contains content_provider_detailed_output.Tool.stdout "Fetch body");
      (match content_provider_detailed_metadata with
       | Some metadata ->
         let metadata = Yojson.Basic.to_string metadata in
         assert (contains metadata "\"mwmbl\"");
         assert (contains metadata "\"searxng\"");
         assert (not (contains metadata "\"fetchId\":null"))
       | None -> failwith "content provider detailed result has no metadata");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "auto-provider-list"; name = "web_search";
                   arguments =
                     `Assoc
                       ["query", `String "x";
                        "provider", `List [`String "auto"; `String "mwmbl"]] }
       with
       | Error error -> assert (contains error "cannot be combined")
       | Ok _ -> failwith "auto mixed with provider names was accepted");
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      let mojeek_response = Filename.concat directory "mojeek-response.json" in
      write mojeek_response
        "{\"response\":{\"results\":[{\"url\":\"https://mojeek.example\",\"title\":\"Mojeek result\",\"desc\":\"primary\"}]}}";
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" mojeek_response;
      let mojeek_primary = ok (Web.execute ~query:"test query") in
      assert (contains mojeek_primary.Tool.stdout "Mojeek result");
      assert (not (contains mojeek_primary.Tool.stdout "mojeek: no results"));
      assert (index_of mojeek_primary.Tool.stdout "Engine notes:"
              < index_of mojeek_primary.Tool.stdout "Search ID:");
      (match search_id_of mojeek_primary.Tool.stdout with
       | Some id ->
         let cached = ok (Search_store.load_search ~id) in
         assert (contains cached "mwmbl: no results")
       | None -> failwith "fallback search result has no search ID");
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" "";
      Unix.putenv "MOJEEK_API_KEY" "";
      let unavailable = ok (Web.execute ~query:"test query") in
      assert (contains unavailable.Tool.stdout "mojeek: API key not configured");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "unconfigured-provider"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "test query"; "provider", `String "mojeek"] }
       with
       | Error error -> assert (contains error "API key not configured")
       | Ok _ -> failwith "unconfigured explicit provider was accepted");
      Unix.putenv "MOJEEK_API_KEY" "test-key";
      let kagi_response = Filename.concat directory "kagi-response.json" in
      write kagi_response
        "{\"data\":{\"search\":[{\"url\":\"https://kagi.example\",\"title\":\"Kagi result\",\"snippet\":\"primary\"}]}}";
      Unix.putenv "CURL_KAGI_RESPONSE_FILE" kagi_response;
      let kagi_primary = ok (Web.execute ~query:"test query") in
      assert (contains kagi_primary.Tool.stdout "Kagi result");
      assert (not (contains kagi_primary.Tool.stdout "kagi: no results"));
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" mojeek_response;
      let all_result =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "all-provider"; name = "web_search";
                     arguments = `Assoc ["query", `String "test query"; "provider", `String "all"] })
      in
      assert (contains all_result.Tool.stdout "Example");
      assert (contains all_result.Tool.stdout "Mojeek result");
      assert (contains all_result.Tool.stdout "Kagi result");
      assert (not (contains all_result.Tool.stdout "Provider: command"));
      let all_detailed_output, all_detailed_metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "all-detailed"; name = "web_search";
                     arguments = `Assoc ["query", `String "test query"; "provider", `String "all"] })
      in
      assert (contains all_detailed_output.Tool.stdout "Mojeek result");
      assert (contains all_detailed_output.Tool.stdout "Kagi result");
      (match all_detailed_metadata with
       | Some metadata ->
         let metadata = Yojson.Basic.to_string metadata in
         assert (contains metadata "\"providers\"");
         assert (not (contains metadata "\"mwmbl\""));
         assert (contains metadata "\"mojeek\"");
         assert (contains metadata "\"kagi\"");
         assert (contains metadata "\"searxng\"");
         assert (not (contains metadata "\"responseId\":null"))
       | None -> failwith "all-provider detailed result has no metadata");
      let all_limited =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "all-limited"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query"; "provider", `String "all";
                               "numResults", `Int 1] })
      in
      assert (contains all_limited.Tool.stdout "Mojeek result");
      assert (not (contains all_limited.Tool.stdout "Kagi result"));
      assert (not (contains all_limited.Tool.stdout "Example"));
      let all_limited_detailed_output, all_limited_detailed_metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "all-limited-detailed"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query"; "provider", `String "all";
                               "numResults", `Int 1] })
      in
      assert (contains all_limited_detailed_output.Tool.stdout "Mojeek result");
      assert (not (contains all_limited_detailed_output.Tool.stdout "Kagi result"));
      assert (not (contains all_limited_detailed_output.Tool.stdout "Example"));
      (match all_limited_detailed_metadata with
       | Some metadata ->
         let metadata = Yojson.Basic.to_string metadata in
         assert (contains metadata "\"mojeek\"");
         assert (not (contains metadata "\"kagi\""));
         assert (not (contains metadata "\"searxng\""))
       | None -> failwith "limited all-provider detailed result has no metadata");
      let duplicate_mojeek = Filename.concat directory "duplicate-mojeek.json" in
      write duplicate_mojeek
        "{\"response\":{\"results\":[{\"url\":\"https://duplicate.example\",\"title\":\"Duplicate Mojeek\",\"desc\":\"primary\"}]}}";
      let duplicate_kagi = Filename.concat directory "duplicate-kagi.json" in
      write duplicate_kagi
        "{\"data\":{\"search\":[{\"url\":\"https://duplicate.example\",\"title\":\"Duplicate Kagi\",\"snippet\":\"primary\"}]}}";
      let duplicate_searxng = Filename.concat directory "duplicate-searxng.json" in
      write duplicate_searxng
        "{\"results\":[{\"title\":\"Duplicate SearXNG\",\"url\":\"https://duplicate.example\",\"content\":\"primary\"}]}";
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" duplicate_mojeek;
      Unix.putenv "CURL_KAGI_RESPONSE_FILE" duplicate_kagi;
      Unix.putenv "CURL_RESPONSE_FILE" duplicate_searxng;
      let duplicate_all =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "duplicate-all"; name = "web_search";
                     arguments = `Assoc ["query", `String "test query"; "provider", `String "all"] })
      in
      assert (contains duplicate_all.Tool.stdout "Duplicate Mojeek");
      assert (not (contains duplicate_all.Tool.stdout "Duplicate Kagi"));
      assert (not (contains duplicate_all.Tool.stdout "Duplicate SearXNG"));
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" mojeek_response;
      Unix.putenv "CURL_KAGI_RESPONSE_FILE" kagi_response;
      Unix.putenv "CURL_RESPONSE_FILE" response;
      let bad_mwmbl = Filename.concat directory "bad-mwmbl.json" in
      write bad_mwmbl "not-json";
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" bad_mwmbl;
      let partial_all =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "partial-all"; name = "web_search";
                     arguments = `Assoc ["query", `String "test query"; "provider", `String "all"] })
      in
      assert (contains partial_all.Tool.stdout "Mojeek result");
      assert (contains partial_all.Tool.stdout "Kagi result");
      assert (contains partial_all.Tool.stderr "mwmbl");
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      let all_stats = Filename.concat directory "all-stats.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" all_stats;
      Unix.putenv "CURL" "curl";
      (match Web.execute_provider_detailed ~provider:"all" ~query:"test query" with
       | Error _ -> ()
       | Ok _ -> failwith "all-provider failure was accepted");
      let all_stats_text = read all_stats in
      assert (contains all_stats_text "\"ok\":false");
      assert (contains all_stats_text "\"winner\":null");
      Unix.putenv "CURL" curl;
      let original_response = read response in
      write response "{\"results\":[]}";
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" "";
      Unix.putenv "CURL_KAGI_RESPONSE_FILE" "";
      let empty_stats = Filename.concat directory "empty-all-stats.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" empty_stats;
      let empty_all = ok (Web.execute_provider_detailed ~provider:"all" ~query:"test query") in
      assert (not empty_all.has_results);
      let empty_stats_text = read empty_stats in
      assert (contains empty_stats_text "\"ok\":false");
      assert (contains empty_stats_text "\"winner\":null");
      assert (not (contains empty_stats_text "\"winner\":\"all\""));
      write response original_response;
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      Unix.putenv "CURL" curl;
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" "";
      Unix.putenv "CURL_KAGI_RESPONSE_FILE" "";
      Unix.putenv "KAGI_API_KEY" "";
      let kagi_unavailable = ok (Web.execute ~query:"test query") in
      assert (contains kagi_unavailable.Tool.stdout "kagi: API key not configured");
      Unix.putenv "KAGI_API_KEY" "test-key";
      let command = Filename.concat directory "fake-command" in
      let command_args_log = Filename.concat directory "command-args.log" in
      write command
        "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$COMMAND_ARGS_LOG\"\nprintf '%s' '[{\"title\":\"Command result\",\"url\":\"https://command.example/page\",\"abstract\":\"primary\"}]'\n";
      Unix.chmod command 0o755;
      Unix.putenv "COMMAND_ARGS_LOG" command_args_log;
      let template =
        Yojson.Basic.to_string
          (`List [`String command; `String "--query={query}"; `String "{limit}"])
      in
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" template;
      let command_primary = ok (Web.execute ~query:"test query") in
      assert (contains command_primary.Tool.stdout "Command result");
      assert (contains command_primary.Tool.stdout "https://command.example/page");
      assert (contains command_primary.Tool.stdout "primary");
      assert (contains (read command_args_log) "--query=test query");
      assert (contains (read command_args_log) "5");
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" "";
      let unconfigured = ok (Web.execute ~query:"test query") in
      assert (contains unconfigured.Tool.stdout "command: not configured");
      let args = read args_log in
      assert (contains args "q=test query");
      assert (contains args "format=json");
      assert (contains args "--location");
      assert (contains args "--proto-redir");
      assert (contains args "=http,https");
      let curl_link = Filename.concat directory "curl-link" in
      Unix.symlink curl curl_link;
      Unix.putenv "CURL" curl_link;
      let _ = ok (Web.execute ~query:"test query") in
      Unix.putenv "CURL" curl;
      (match Web.execute ~query:"" with
       | Error _ -> ()
       | Ok _ -> failwith "empty search query was accepted");
      Unix.putenv "BOILERPLATE_SEARCH_URL" "file:///tmp/search";
      (match Web.execute ~query:"x" with
       | Error _ -> ()
       | Ok _ -> failwith "non-HTTP search endpoint was accepted");
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9";
      Unix.putenv "CURL" "curl";
      (match Web.execute ~query:"x" with
       | Error _ -> ()
       | Ok _ -> failwith "relative CURL path was accepted");
      Unix.putenv "CURL" curl;
      write response
        "{\"results\":[42,{\"title\":\"Good\",\"url\":\"https://good.example\",\"content\":\"ok\"}]}";
      let output = ok (Web.execute ~query:"x") in
      assert (contains output.Tool.stdout "Good");
      assert (contains output.Tool.stdout "Engine notes");
      assert (contains output.Tool.stdout "skipped malformed result");
      let filtered_empty =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "filtered-empty"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "x";
                               "domainFilter", `List [`String "other.example"]] })
      in
      assert (contains filtered_empty.Tool.stdout "No results");
      assert (contains filtered_empty.Tool.stdout "skipped malformed result");
      let results =
        List.init 12 (fun index ->
            Printf.sprintf
              "{\"title\":\"Result %d\",\"url\":\"https://example.com/%d\",\"content\":\"ok\"}"
              index index)
        |> String.concat ","
      in
      write response ("{\"results\":[" ^ results ^ "]}");
      let limited =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "limited"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "x"; "numResults", `Int 2] })
      in
      assert (contains limited.Tool.stdout "Result 0");
      assert (contains limited.Tool.stdout "Result 1");
      assert (not (contains limited.Tool.stdout "Result 2"));
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "invalid-limit"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "x"; "numResults", `Int 0] }
       with
       | Error _ -> ()
       | Ok _ -> failwith "zero numResults was accepted");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "excessive-limit"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "x"; "numResults", `Int 21] }
       with
       | Error _ -> ()
       | Ok _ -> failwith "numResults above 20 was accepted");
      let recency_limited =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "recency-limited"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "x"; "provider", `String "searxng";
                               "recencyFilter", `String "week"; "numResults", `Int 1] })
      in
      assert (contains recency_limited.Tool.stdout "Result 0");
      assert (not (contains recency_limited.Tool.stdout "Result 1"));
      assert (contains (read args_log) "time_range=week");
      write response
        "{\"results\":[{\"title\":\"Other\",\"url\":\"https://other.org\",\"content\":\"other\"},{\"title\":\"Wanted\",\"url\":\"https://example.com\",\"content\":\"wanted\"}]}";
      let filtered_limit =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "filtered-limit"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "x"; "numResults", `Int 1;
                               "domainFilter", `List [`String "example.com"]] })
      in
      assert (contains filtered_limit.Tool.stdout "Wanted");
      assert (not (contains filtered_limit.Tool.stdout "Other"));
      write response ("{\"results\":[" ^ results ^ "]}");
      let output = ok (Web.execute ~query:"x") in
      assert (contains output.Tool.stdout "Result 4");
      assert (not (contains output.Tool.stdout "Result 5"));
      write response (String.make 1_048_577 ' ');
      (match Web.execute ~query:"x" with
       | Error _ -> ()
       | Ok _ -> failwith "oversized response was accepted");
      write response
        "{\"results\":[{\"title\":\"Good\",\"url\":\"https://good.example\",\"content\":\"ok\"}]}";
      let multi =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "multi"; name = "web_search";
                     arguments =
                       `Assoc
                         ["queries",
                          `List [`String "first query"; `String "second query"]] })
      in
      assert (contains multi.Tool.stdout "Query: first query");
      assert (contains multi.Tool.stdout "Query: second query");
      assert (contains multi.Tool.stdout "Good");
      let multi_content_response = Filename.concat directory "multi-content-response.json" in
      write multi_content_response
        "{\"results\":[{\"title\":\"Example\",\"url\":\"https://93.184.216.34\",\"content\":\"Example content\"}]}";
      Unix.putenv "CURL_RESPONSE_FILE" multi_content_response;
      let multi_detailed_output, multi_detailed_metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "multi-detailed"; name = "web_search";
                     arguments =
                       `Assoc
                         ["queries", `List [`String "first query"; `String "second query"];
                          "includeContent", `Bool true] })
      in
      assert (contains multi_detailed_output.Tool.stdout "Query: first query");
      assert (contains multi_detailed_output.Tool.stdout "Query: second query");
      assert (contains multi_detailed_output.Tool.stdout "Fetch body");
      (match multi_detailed_metadata with
       | Some metadata ->
         (match response_id_of_details metadata with
          | Some id ->
            let cached = ok (Search_store.load_search ~id) in
            let retained = ok (fetch_retained directory id []) in
            assert (retained.Tool.stdout = cached)
          | None -> failwith "multi detailed result has no response ID");
         let metadata = Yojson.Basic.to_string metadata in
         assert (contains metadata "first query");
         assert (contains metadata "second query");
         assert (not (contains metadata "\"responseId\":null"));
         assert (not (contains metadata "\"fetchId\":null"))
       | None -> failwith "multi detailed result has no metadata");
      Unix.putenv "CURL_RESPONSE_FILE" response;
      let single_list =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "single-list"; name = "web_search";
                     arguments =
                       `Assoc ["queries", `List [`String "only query"]] })
      in
      assert (contains single_list.Tool.stdout "Query: only query");
      assert (multi.Tool.exit_code = 0);
      (match Web.execute_queries ~queries:[] with
       | Error _ -> ()
       | Ok _ -> failwith "empty query list was accepted");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:{ Model.argument_error = None; Model.id = "invalid-provider"; name = "web_search";
                   arguments =
                     `Assoc ["query", `String "x"; "provider", `String "unknown"] }
       with
       | Error error -> assert (contains error "unknown search provider")
       | Ok _ -> failwith "unknown provider was accepted");
      let failing_curl = Filename.concat directory "failing-curl" in
      write failing_curl "#!/bin/sh\nexit 1\n";
      Unix.chmod failing_curl 0o755;
      Unix.putenv "CURL" failing_curl;
      let failed = ok (Web.execute_queries ~queries:["bad query"]) in
      assert (failed.Tool.exit_code = 1);
      assert (contains failed.Tool.stderr "bad query");
      assert (contains failed.Tool.stdout "Error:");
      Unix.putenv "CURL" curl;
      let cache_file = Filename.concat directory "not-a-directory" in
      write cache_file "x";
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" cache_file;
      let output = ok (Web.execute ~query:"x") in
      assert (not (contains output.Tool.stdout "Search ID:")))

let test_command_provider () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND_TIMEOUT" "1";
      Unix.putenv "MOJEEK_API_KEY" "";
      Unix.putenv "KAGI_API_KEY" "";
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      let curl_args_log = Filename.concat directory "curl-args.log" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\n: > \"$CURL_ARGS_LOG\"\nfor arg in \"$@\"; do printf '%s\\n' \"$arg\" >> \"$CURL_ARGS_LOG\"; done\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"results\":[]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_ARGS_LOG" curl_args_log;
      Unix.putenv "BOILERPLATE_SEARCH_URL" "file:///command-must-win";
      let response = Filename.concat directory "command-response.json" in
      let args_log = Filename.concat directory "command-args.log" in
      let command = Filename.concat directory "fake-command" in
      write command
        "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$COMMAND_ARGS_LOG\"\nif [ -n \"${COMMAND_SLEEP:-}\" ]; then sleep \"$COMMAND_SLEEP\"; fi\ncase \"${COMMAND_MODE:-success}\" in\n  nonzero) printf 'failure detail' >&2; exit 7 ;;\n  invalid) printf 'not-json' ;;\n  *) cat \"$COMMAND_RESPONSE_FILE\" ;;\nesac\n";
      Unix.chmod command 0o755;
      Unix.putenv "COMMAND_ARGS_LOG" args_log;
      Unix.putenv "COMMAND_RESPONSE_FILE" response;
      Unix.putenv "COMMAND_MODE" "success";
      Unix.putenv "COMMAND_SLEEP" "";
      let configure_command () =
        let template =
          Yojson.Basic.to_string
            (`List
               [`String command; `String "--query={query}";
                `String "--limit={limit}"; `String "--unknown={unknown}"])
        in
        Unix.putenv "BOILERPLATE_SEARCH_COMMAND" template
      in
      configure_command ();
      write response
        "[{\"title\":\"First\",\"url\":\"https://one.example\",\"abstract\":\"Abstract text\"},42,{\"title\":\"Second\",\"url\":\"https://two.example\",\"snippet\":\"Snippet text\"}]";
      let first =
        ok
          (Web.execute_provider_detailed_filtered_with_limit ~provider:"command"
             ~result_limit:1 ~domain_filter:None ~query:"query with spaces")
      in
      assert (first.winner = Some "command");
      assert (first.providers = ["command"]);
      assert (first.result_count = 1);
      assert ((List.hd first.results).Rerank.content = "Abstract text");
      assert (contains first.output.Tool.stdout "skipped malformed result");
      assert (contains (read args_log) "--query=query with spaces");
      assert (contains (read args_log) "--limit=1");
      assert (contains (read args_log) "--unknown={unknown}");
      assert (contains (read (Filename.concat directory "stats.jsonl"))
                "\"engine\":\"command\"");
      write response
        "{\"results\":[{\"title\":\"Wanted second\",\"url\":\"https://example.com/first\",\"content\":\"second\"},{\"title\":\"Other\",\"url\":\"https://other.org\",\"content\":\"other\"},{\"title\":\"Wanted\",\"url\":\"https://example.com/second\",\"abstract\":\"wanted\"}]}";
      let filtered =
        ok
          (Web.execute_provider_detailed_filtered_with_limit ~provider:"command"
             ~result_limit:1 ~domain_filter:(Some ["example.com"]) ~query:"filtered")
      in
      assert (filtered.result_count = 1);
      assert ((List.hd filtered.results).Rerank.title = "Wanted second");
      assert (not (contains filtered.output.Tool.stdout "Other"));
      assert (contains (read args_log) "--limit=1");
      let literal_command = Filename.concat directory "literal-{query}" in
      Unix.symlink command literal_command;
      let appended_template =
        Yojson.Basic.to_string (`List [`String literal_command; `String "--fixed"])
      in
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" appended_template;
      let marker = Filename.concat directory "shell-injection-marker" in
      let query = Printf.sprintf "appended query; touch %s" marker in
      let _ = ok (Web.execute_provider ~provider:"command" ~query) in
      assert (contains (read args_log) "appended query; touch");
      assert (not (Sys.file_exists marker));
      configure_command ();
      let expect_command_error fragment =
        match Web.execute_provider ~provider:"command" ~query:"failure" with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("command accepted invalid response: " ^ fragment)
      in
      Unix.putenv "COMMAND_MODE" "invalid";
      expect_command_error "invalid JSON";
      Unix.putenv "COMMAND_MODE" "nonzero";
      expect_command_error "status 7";
      expect_command_error "failure detail";
      Unix.putenv "COMMAND_MODE" "success";
      Unix.putenv "COMMAND_SLEEP" "2";
      expect_command_error "timed out after 1 seconds";
      Unix.putenv "COMMAND_SLEEP" "";
      write response (String.make 1_048_577 ' ');
      expect_command_error "exceeds 1 MiB";
      List.iter
        (fun (value, fragment) ->
          Unix.putenv "BOILERPLATE_SEARCH_COMMAND" value;
          expect_command_error fragment)
        ["not-json", "invalid JSON"; "[]", "empty array";
         "[\"\"]", "executable must not be empty";
         "[\"command\",1]", "array of strings"];
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" "";
      (match Web.execute_provider ~provider:"command" ~query:"unconfigured" with
       | Error error -> assert (contains error "command: not configured")
       | Ok _ -> failwith "unconfigured explicit command provider was accepted");
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9";
      let unconfigured = ok (Web.execute ~query:"unconfigured") in
      assert (contains unconfigured.Tool.stdout "command: not configured");
      write response
        "{\"results\":[{\"title\":\"Command all\",\"url\":\"https://command.example\",\"content\":\"command\"}]}";
      configure_command ();
      Unix.putenv "BOILERPLATE_SEARCH_URL" "file:///command-must-win";
      let automatic = ok (Web.execute ~query:"automatic") in
      assert (contains automatic.Tool.stdout "Command all");
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9";
      let all = ok (Web.execute_provider ~provider:"all" ~query:"all") in
      assert (contains all.Tool.stdout "Provider: command");
      assert (contains all.Tool.stdout "Command all");
      let provider_array =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:
               { Model.argument_error = None; Model.id = "command-array"; name = "web_search";
                 arguments =
                   `Assoc
                     ["query", `String "array";
                      "provider", `List [`String "command"; `String "mwmbl"]] })
      in
      assert (contains provider_array.Tool.stdout "Provider: command");
      (match
         Tools.execute ~session_dir:directory ~id:"demo"
           ~call:
             { Model.argument_error = None; Model.id = "command-recency"; name = "web_search";
               arguments =
                 `Assoc
                   ["query", `String "recency"; "provider", `String "command";
                    "recencyFilter", `String "day"] }
       with
       | Error error -> assert (contains error "not supported by this provider")
       | Ok _ -> failwith "command provider accepted recencyFilter"))

let test_command_provider_with_rerank_endpoint () =
  with_temp_dir (fun directory ->
      let response = Filename.concat directory "command-response.json" in
      write response
        "{\"results\":[{\"title\":\"First\",\"url\":\"https://first.example\",\"content\":\"first\"},{\"title\":\"Second\",\"url\":\"https://second.example\",\"content\":\"second\"}]}";
      let command = Filename.concat directory "fake-command" in
      write command "#!/bin/sh\ncat \"$COMMAND_RESPONSE_FILE\"\n";
      Unix.chmod command 0o755;
      Unix.putenv "COMMAND_RESPONSE_FILE" response;
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND"
        (Yojson.Basic.to_string
           (`List [`String command; `String "--query={query}"]));
      let args_log = Filename.concat directory "rerank-curl-args.log" in
      let request_log = Filename.concat directory "rerank-request.json" in
      let curl = Filename.concat directory "fake-rerank-curl" in
      write curl
        "#!/bin/sh\nout=\nrequest=\n: > \"$CURL_ARGS_LOG\"\nfor arg in \"$@\"; do printf '%s\\n' \"$arg\" >> \"$CURL_ARGS_LOG\"; done\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    --data-binary) request=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nif [ -n \"$request\" ]; then cp \"${request#@}\" \"$RERANK_REQUEST_LOG\"; fi\nprintf '%s' '{\"results\":[{\"index\":0,\"score\":0.1},{\"index\":1,\"score\":0.9}]}' > \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_ARGS_LOG" args_log;
      Unix.putenv "RERANK_REQUEST_LOG" request_log;
      Unix.putenv "BOILERPLATE_RERANK_URL" "http://127.0.0.1:9/rerank";
      Unix.putenv "BOILERPLATE_RERANK_MODEL" "local-reranker";
      Unix.putenv "BOILERPLATE_RERANK_API_KEY" "";
      Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "5";
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let search =
        ok (Web.execute_provider_detailed ~provider:"command" ~query:"combined")
      in
      assert (List.map (fun result -> result.Rerank.position) search.Web.results = [1; 0]);
      assert (List.map (fun result -> result.Rerank.title) search.Web.results = ["Second"; "First"]);
      let request = read request_log in
      assert (contains request "\"query\":\"combined\"");
      assert (contains request "\"documents\"");
      assert (contains request "Second\\nsecond");
      assert (contains (read args_log) "http://127.0.0.1:9/rerank");
      (match search_id_of search.Web.output.Tool.stdout with
       | Some id ->
         let cached = ok (Search_store.load_search ~id) in
         let retained = ok (fetch_retained directory id []) in
         assert (retained.Tool.stdout = cached)
       | None -> failwith "command search has no retained responseId"))

let test_long_output () =
  with_temp_dir (fun directory ->
      let response = Filename.concat directory "response.json" in
      let curl = Filename.concat directory "fake-curl" in
      write curl

        "#!/bin/sh\nout=\nargs=\"$@\"\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncase \"$args\" in\n  *mwmbl.org*)\n    if [ -n \"${CURL_MWMBL_RESPONSE_FILE:-}\" ]; then\n      cp \"$CURL_MWMBL_RESPONSE_FILE\" \"$out\"\n    else\n      printf '%s' '{\"results\":[]}' > \"$out\"\n    fi ;;\n  *mojeek.com*)\n    printf '%s' '{\"response\":{\"results\":[]}}' > \"$out\" ;;\n  *kagi.com*)\n    printf '%s' '{\"data\":{\"search\":[]}}' > \"$out\" ;;\n  *93.184.216.34*)\n    cp \"$CURL_HTML_RESPONSE_FILE\" \"$out\" ;;\n  *)\n    cp \"$CURL_RESPONSE_FILE\" \"$out\" ;;\nesac\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_RESPONSE_FILE" response;
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search";
      Unix.putenv "MOJEEK_API_KEY" "";
      Unix.putenv "KAGI_API_KEY" "";
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" "";
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND_TIMEOUT" "";
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let long_results =
        List.init 12 (fun index ->
            Printf.sprintf
              "{\"title\":\"Long %d\",\"url\":\"https://example.com/%d\",\"content\":\"%s\"}"
              index index (String.make 1000 'x')
          )
        |> String.concat ","
      in
      write response ("{\"results\":[" ^ long_results ^ "]}");
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      Unix.putenv "CURL_MOJEEK_RESPONSE_FILE" "";
      Unix.putenv "CURL_KAGI_RESPONSE_FILE" "";
      let long_output =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "long-all"; name = "web_search";
                     arguments =
                       `Assoc ["query", `String "test query"; "numResults", `Int 20] })
      in
      assert (String.length long_output.Tool.stdout <= 8000);
      assert (contains long_output.Tool.stdout "[results truncated]");
      assert (long_output.Tool.truncated);
      assert (contains long_output.Tool.stdout "Engine notes:");
      (match search_id_of long_output.Tool.stdout with
       | Some id ->
         let cached = ok (Search_store.load_search ~id) in
         assert (String.length cached <= 8000);
         assert (contains cached "Engine notes:");
         let retained = ok (fetch_retained directory id []) in
         assert (retained.Tool.stdout = cached)
       | None -> failwith "long search result has no search ID");
      let before_aggregate = cache_ids directory in
      let aggregate_output =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "long-aggregate"; name = "web_search";
                     arguments =
                       `Assoc
                         ["queries",
                          `List [`String "first query"; `String "second query"];
                          "provider", `String "searxng"; "numResults", `Int 20] })
      in
      let aggregate_ids =
        List.filter (fun id -> not (List.mem id before_aggregate)) (cache_ids directory)
      in
      assert (String.length aggregate_output.Tool.stdout <= 8000);
      assert (contains aggregate_output.Tool.stdout "[results truncated]");
      assert (aggregate_output.Tool.truncated);
      assert_all_retained_handles directory aggregate_output aggregate_ids;
      let before_direct = cache_ids directory in
      let direct_aggregate =
        ok
          (Web.execute_provider_queries ~provider:"searxng"
             ~queries:["first query"; "second query"])
      in
      let direct_ids =
        List.filter (fun id -> not (List.mem id before_direct)) (cache_ids directory)
      in
      assert (String.length direct_aggregate.Tool.stdout <= 8000);
      assert (contains direct_aggregate.Tool.stdout "[results truncated]");
      assert (direct_aggregate.Tool.truncated);
      assert_all_retained_handles directory direct_aggregate direct_ids;
      let provider_response = Filename.concat directory "provider-response.json" in
      write provider_response ("{\"results\":[" ^ long_results ^ "]}");
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" provider_response;
      let before_providers = cache_ids directory in
      let provider_array_output =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "long-providers"; name = "web_search";
                     arguments =
                       `Assoc
                         ["query", `String "provider handles";
                          "provider", `List [`String "searxng"; `String "mwmbl"];
                          "numResults", `Int 20] })
      in
      let provider_ids =
        List.filter (fun id -> not (List.mem id before_providers)) (cache_ids directory)
      in
      assert (String.length provider_array_output.Tool.stdout <= 8000);
      assert (contains provider_array_output.Tool.stdout "[results truncated]");
      assert (provider_array_output.Tool.truncated);
      assert_all_retained_handles directory provider_array_output provider_ids;
      Unix.putenv "CURL_MWMBL_RESPONSE_FILE" "";
      let content_response = Filename.concat directory "content-response.json" in
      write content_response
        "{\"results\":[{\"title\":\"Content\",\"url\":\"https://93.184.216.34\",\"content\":\"short\"}]}";
      let content_html = Filename.concat directory "content-response.html" in
      write content_html
        ("<html><body><p>" ^ String.make 40000 'x' ^ "</p></body></html>");
      Unix.putenv "CURL_RESPONSE_FILE" content_response;
      Unix.putenv "CURL_HTML_RESPONSE_FILE" content_html;
      let long_content =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "long-content"; name = "web_search";
                     arguments =
                       `Assoc
                         ["query", `String "test query"; "provider", `String "searxng";
                          "includeContent", `Bool true] })
      in
      assert (String.length long_content.Tool.stdout <= 8000);
      assert (contains long_content.Tool.stdout "[results truncated]");
      assert (long_content.Tool.truncated);
      assert_retained_handle directory long_content
      )

let test_endpoint_join () =
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9";
  assert (ok (Web.endpoint ()) = "http://127.0.0.1:9/search");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search";
  assert (ok (Web.endpoint ()) = "http://127.0.0.1:9/search");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search/";
  assert (ok (Web.endpoint ()) = "http://127.0.0.1:9/search");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search/search";
  assert (ok (Web.endpoint ()) = "http://127.0.0.1:9/search/search");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "";
  Unix.putenv "SEARXNG_URL" "http://127.0.0.1:9/search";
  assert (ok (Web.endpoint ()) = "http://127.0.0.1:9/search");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search//";
  assert (ok (Web.endpoint ()) = "http://127.0.0.1:9/search");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://";
  (match Web.endpoint () with
   | Error _ -> ()
   | Ok _ -> failwith "empty HTTP authority was accepted");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:99999/search";
  (match Web.endpoint () with
   | Error _ -> ()
   | Ok _ -> failwith "out-of-range endpoint port was accepted");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:abc/search";
  (match Web.endpoint () with
   | Error _ -> ()
   | Ok _ -> failwith "non-numeric endpoint port was accepted")

let test_domain_filter () =
  assert (Web.valid_http_scheme "https://example.com");
  assert (not (Web.valid_http_scheme "file:///etc/passwd"));
  assert (not (Web.valid_http_scheme "http://user@example.com"));
  assert (not (Web.valid_http_scheme "http://exa mple.com"));
  assert (Web.valid_port "http://example.com:80");
  assert (Web.valid_port "http://[::1]:80");
  assert (not (Web.valid_port "http://[::1]:"));
  assert (not (Web.valid_port "http://example.com:abc"));
  assert (not (Web.valid_port "http://example.com:80:90"));
  assert (not (Web.valid_port "http://example.com:0"));
  assert (not (Web.valid_port "http://example.com:99999"));
  assert (not (Web.valid_http_scheme "http://[::1]junk"));
  assert (Web.domain_filter_allows ["example.com"] "https://example.com/path");
  assert (Web.domain_filter_allows ["example.com"] "https://sub.example.com/path");
  assert (not (Web.domain_filter_allows ["example.com"] "https://notexample.com"));
  assert (Web.domain_filter_allows ["-example.com"] "https://good.example");
  assert (not (Web.domain_filter_allows ["-example.com"] "https://sub.example.com"));
  assert (Web.domain_filter_allows ["https://example.com"] "https://example.com");
  assert (not (Web.domain_filter_allows ["-https://example.com"] "https://example.com"));
  assert (Web.domain_filter_allows [] "https://example.com");
  assert (Web.domain_filter_allows ["EXAMPLE.COM"] "https://EXAMPLE.COM./");
  assert (Web.domain_filter_allows ["example.com."] "https://example.com");
  assert (not (Web.domain_filter_allows ["example.com"; "-sub.example.com"]
                 "https://sub.example.com"));
  assert (Web.domain_filter_allows ["example.com"; "-sub.example.com"]
            "https://example.com");
  assert (Web.domain_filter_allows ["not a domain"] "https://example.com");
  assert (Web.domain_filter_query ~query:"x" (Some ["example.com"]) = "x site:example.com");
  assert (Web.domain_filter_query ~query:"x" (Some ["a.com"; "b.com"])
          = "x site:a.com OR site:b.com");
  assert (Web.domain_filter_query ~query:"x" (Some ["-example.com"]) = "x -site:example.com");
  assert (Web.domain_filter_query ~query:"x" None = "x");
  assert (Web.valid_recency_filter "day");
  assert (not (Web.valid_recency_filter "hour"));
  Unix.putenv "BOILERPLATE_SEARCH_URL" "";
  Unix.putenv "SEARXNG_URL" "";
  (match
     Web.execute_searxng_detailed_with_recency ~result_limit:5 ~domain_filter:None
       ~recency_filter:(Some "hour") ~query:"x"
   with
   | Error error -> assert (contains error "recencyFilter")
   | Ok _ -> failwith "invalid direct recency filter was accepted");
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9"

let test_truncate () =
  assert (Web.truncate "abc" 10 = "abc");
  assert (Web.truncate "abc" 3 = "abc");
  assert (Web.truncate "abc" 0 = "");
  assert (Web.truncate "abcdef" 3 = "abc");
  (* A limit landing on a UTF-8 continuation byte backs up to the boundary. *)
  let text = "\xc3\xa9x" in
  assert (Web.truncate text 1 = "");
  assert (Web.truncate text 2 = "\xc3\xa9");
  assert (Web.truncate text 3 = "\xc3\xa9x")

let test_search_handle_restoration () =
  let ids = List.init 4 (fun index -> "id-" ^ string_of_int index) in
  let original =
    String.concat "\n\n"
      (List.map (fun id -> "result\n\nSearch ID: " ^ id) ids)
  in
  let stdout =
    String.make (Web.max_output_bytes - 5) 'x' ^ "\n\nSearch ID: id-0"
  in
  let restored, truncated = Web.ensure_search_handle ~original stdout in
  assert truncated;
  assert (String.length restored <= Web.max_output_bytes);
  List.iter (fun id -> assert (contains restored ("Search ID: " ^ id))) ids;
  let restored_again, truncated_again =
    Web.ensure_search_handle ~original restored
  in
  assert (not truncated_again);
  assert (restored_again = restored)

(* The child process preserves absence in the parent; this runtime has no
   Unix.unsetenv. Restoring present values also covers assertion failures. *)
let with_url_env f =
  Test_support.run_isolated (fun () ->
    let previous =
      List.map (fun name -> name, Sys.getenv_opt name)
        ["BOILERPLATE_SEARCH_URL"; "SEARXNG_URL"]
    in
    let restore () =
      List.iter
        (fun (name, value) ->
          match value with
          | Some value -> Unix.putenv name value
          | None -> ())
        previous
    in
    Fun.protect ~finally:restore f)

let test_endpoint_error_paths () =
  let previous_search = Sys.getenv_opt "BOILERPLATE_SEARCH_URL" in
  let previous_searxng = Sys.getenv_opt "SEARXNG_URL" in
  with_url_env (fun () ->
    let expect_error fragment =
    match Web.endpoint () with
    | Error error -> assert (contains error fragment)
    | Ok _ -> failwith ("endpoint accepted value expected to fail with: " ^ fragment)
  in
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search?x=1";
  expect_error "must not contain a query or fragment";
  Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search#frag";
  expect_error "must not contain a query or fragment";
  Unix.putenv "BOILERPLATE_SEARCH_URL" "ftp://127.0.0.1:9/search";
  expect_error "search endpoint must use http or https";
  Unix.putenv "BOILERPLATE_SEARCH_URL" "   ";
  Unix.putenv "SEARXNG_URL" "   ";
    expect_error "must be set");
  assert (Sys.getenv_opt "BOILERPLATE_SEARCH_URL" = previous_search);
  assert (Sys.getenv_opt "SEARXNG_URL" = previous_searxng)

let test_web_search_uses_rerank_endpoint () =
  with_temp_dir (fun directory ->
      let search_response = Filename.concat directory "search-response.json" in
      write search_response
        "{\"results\":[{\"title\":\"first\",\"url\":\"https://a.example\",\"content\":\"a\"},{\"title\":\"second\",\"url\":\"https://b.example\",\"content\":\"b\"}]}";
      let rerank_response = Filename.concat directory "rerank-response.json" in
      write rerank_response
        "{\"results\":[{\"index\":0,\"score\":0.1},{\"index\":1,\"score\":0.9}]}";
      let args_log = Filename.concat directory "curl-args.log" in
      let curl = Filename.concat directory "fake-curl" in
      write curl {|#!/bin/sh
out=
: > "$CURL_ARGS_LOG"
for arg in "$@"; do printf '%s\n' "$arg" >> "$CURL_ARGS_LOG"; done
url=
for arg in "$@"; do url=$arg; done
while [ $# -gt 0 ]; do
  case "$1" in
    --output) out=$2; shift 2 ;;
    *) shift ;;
  esac
done
case "$url" in
  *mwmbl.org*) cp "$WEB_SEARCH_RESPONSE" "$out" ;;
  *127.0.0.1:9/rerank*) cp "$WEB_RERANK_RESPONSE" "$out" ;;
  *) printf 'unexpected URL: %s\n' "$url" >&2; exit 97 ;;
esac
|};
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_ARGS_LOG" args_log;
      Unix.putenv "WEB_SEARCH_RESPONSE" search_response;
      Unix.putenv "WEB_RERANK_RESPONSE" rerank_response;
      Unix.putenv "BOILERPLATE_RERANK_URL" "http://127.0.0.1:9/rerank";
      Unix.putenv "BOILERPLATE_RERANK_MODEL" "local-reranker";
      Unix.putenv "BOILERPLATE_RERANK_API_KEY" "";
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let search =
        ok (Web.execute_provider_detailed ~provider:"mwmbl" ~query:"test")
      in
      assert
        (List.map (fun result -> result.Rerank.position) search.Web.results = [1; 0]);
      assert (contains (read args_log) "http://127.0.0.1:9/rerank"))

let test_web_search_reranker_fallback () =
  with_temp_dir (fun directory ->
      let search_response = Filename.concat directory "search-response.json" in
      write search_response
        "{\"results\":[{\"title\":\"first\",\"url\":\"https://a.example\",\"content\":\"a\"},{\"title\":\"duplicate\",\"url\":\"https://a.example\",\"content\":\"duplicate\"},{\"title\":\"second\",\"url\":\"https://b.example\",\"content\":\"b\"}]}";
      let rerank_response = Filename.concat directory "rerank-response.json" in
      write rerank_response
        "{\"results\":[{\"index\":0,\"score\":0.1},{\"index\":1,\"score\":0.9}]}";
      let args_log = Filename.concat directory "curl-args.log" in
      let curl = Filename.concat directory "fake-curl" in
      write curl {|#!/bin/sh
out=
: > "$CURL_ARGS_LOG"
for arg in "$@"; do printf '%s\n' "$arg" >> "$CURL_ARGS_LOG"; done
url=
for arg in "$@"; do url=$arg; done
while [ $# -gt 0 ]; do
  case "$1" in
    --output) out=$2; shift 2 ;;
    *) shift ;;
  esac
done
case "$url" in
  *mwmbl.org*) cp "$WEB_SEARCH_RESPONSE" "$out" ;;
  *127.0.0.1:9/rerank*)
    if [ "${WEB_RERANK_FAIL:-}" = "1" ]; then
      printf 'reranker down\n' >&2
      exit 1
    fi
    cp "$WEB_RERANK_RESPONSE" "$out" ;;
  *) printf 'unexpected URL: %s\n' "$url" >&2; exit 97 ;;
esac
|};
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_ARGS_LOG" args_log;
      Unix.putenv "WEB_SEARCH_RESPONSE" search_response;
      Unix.putenv "WEB_RERANK_RESPONSE" rerank_response;
      Unix.putenv "BOILERPLATE_RERANK_URL" "http://127.0.0.1:9/rerank";
      Unix.putenv "BOILERPLATE_RERANK_MODEL" "local-reranker";
      Unix.putenv "BOILERPLATE_RERANK_API_KEY" "";
      Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "5";
      Unix.putenv "BOILERPLATE_RERANK_FORMAT" "cohere";
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      Unix.putenv "WEB_RERANK_FAIL" "1";
      let fallback =
        ok (Web.execute_provider_detailed ~provider:"mwmbl" ~query:"test")
      in
      assert (List.map (fun result -> result.Rerank.position) fallback.Web.results = [0; 2]);
      assert (List.map (fun result -> result.Rerank.title) fallback.Web.results = ["first"; "second"]);
      assert
        (List.exists
           (fun note ->
             contains note "reranker unavailable; results not reranked:"
             && contains note "reranker down")
           fallback.Web.notes);
      assert
        (contains fallback.Web.output.Tool.stdout
           "Engine notes: reranker unavailable; results not reranked:");
      Unix.putenv "WEB_RERANK_FAIL" "0";
      let ranked =
        ok (Web.execute_provider_detailed ~provider:"mwmbl" ~query:"test")
      in
      assert (List.map (fun result -> result.Rerank.position) ranked.Web.results = [2; 0]);
      assert (List.map (fun result -> result.Rerank.title) ranked.Web.results = ["second"; "first"]);
      assert
        (not
           (List.exists
              (fun note -> contains note "reranker unavailable; results not reranked:")
              ranked.Web.notes));
      assert
        (not
           (contains ranked.Web.output.Tool.stdout
              "reranker unavailable; results not reranked:")))

let configure_web_curl directory =
  let response = Filename.concat directory "curl-response.json" in
  let args_log = Filename.concat directory "curl-args.log" in
  let config_log = Filename.concat directory "curl-config.log" in
  let error_file = Filename.concat directory "curl-error.txt" in
  let curl = Filename.concat directory "fake-curl" in
  write curl {|#!/bin/sh
out=
config=
: > "$CURL_ARGS_LOG"
for arg in "$@"; do printf '%s\n' "$arg" >> "$CURL_ARGS_LOG"; done
while [ $# -gt 0 ]; do
  case "$1" in
    --output) out=$2; shift 2 ;;
    --config) config=$2; shift 2 ;;
    *) shift ;;
  esac
done
if [ -n "$config" ]; then cp "$config" "$CURL_CONFIG_LOG"; fi
case "${FAKE_CURL_MODE:-success}" in
  fail) cat "$CURL_ERROR_FILE" >&2; exit 22 ;;
  *) cp "$CURL_RESPONSE_FILE" "$out" ;;
esac
|};
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl;
  Unix.putenv "CURL_ARGS_LOG" args_log;
  Unix.putenv "CURL_CONFIG_LOG" config_log;
  Unix.putenv "CURL_RESPONSE_FILE" response;
  Unix.putenv "CURL_ERROR_FILE" error_file;
  Unix.putenv "FAKE_CURL_MODE" "success";
  Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
  Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
  response, args_log, config_log, error_file

let test_curl_config_escaping () =
  with_temp_dir (fun directory ->
      let response, args_log, config_log, _ = configure_web_curl directory in
      let key = "a\"b\\c\nd\re\t\011" in
      Unix.putenv "MOJEEK_API_KEY" key;
      write response "{\"response\":{\"results\":[]}}";
      let _ = ok (Web.execute_provider_detailed ~provider:"mojeek" ~query:"q") in
      let config = read config_log in
      assert (contains config "api_key=a%22b%5Cc%0Ad%0De%09%0B");
      assert (not (contains config key));
      Unix.putenv "KAGI_API_KEY" key;
      write response "{\"data\":{\"search\":[]}}";
      let _ = ok (Web.execute_provider_detailed ~provider:"kagi" ~query:"q") in
      let config = read config_log in
      assert (contains config "Authorization: Bearer a\\\"b\\\\c\\nd\\re\\t\\v");
      assert (not (contains (read args_log) key)))

let test_status_error_bounds () =
  with_temp_dir (fun directory ->
      let _, _, _, error_file = configure_web_curl directory in
      Unix.putenv "KAGI_API_KEY" "secret-key";
      Unix.putenv "FAKE_CURL_MODE" "fail";
      write error_file "secret-key detail";
      (match Web.execute_provider_detailed ~provider:"kagi" ~query:"q" with
       | Error error ->
         assert (contains error "[redacted]");
         assert (not (contains error "secret-key"))
       | Ok _ -> failwith "Kagi failure was accepted");
      write error_file (String.make 1_048_577 'x');
      match Web.execute_provider_detailed ~provider:"kagi" ~query:"q" with
      | Error error ->
        assert (contains error "status 22");
        assert (String.length error < 1024)
      | Ok _ -> failwith "oversized Kagi error was accepted")

let test_kagi_response_bound () =
  with_temp_dir (fun directory ->
      let response, _, _, _ = configure_web_curl directory in
      Unix.putenv "KAGI_API_KEY" "secret-key";
      write response (String.make 1_048_577 'x');
      match Web.execute_provider_detailed ~provider:"kagi" ~query:"q" with
      | Error error -> assert (contains error "exceeds 1 MiB")
      | Ok _ -> failwith "oversized Kagi response was accepted")

let test_searxng_endpoint_failure_recorded () =
  with_temp_dir (fun directory ->
      let stats = Filename.concat directory "stats.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" stats;
      Unix.putenv "BOILERPLATE_SEARCH_URL" "";
      Unix.putenv "SEARXNG_URL" "";
      (match Web.execute_searxng_detailed ~domain_filter:None ~recency_filter:None
               ~query:"q" with
       | Error _ -> ()
       | Ok _ -> failwith "missing SearXNG endpoint was accepted");
      let records =
        read stats |> String.split_on_char '\n'
        |> List.filter (fun line -> line <> "")
        |> List.map Yojson.Basic.from_string
      in
      let field name record =
        match record with
        | `Assoc fields -> List.assoc_opt name fields
        | _ -> None
      in
      assert
        (List.exists
           (fun record ->
             field "engine" record = Some (`String "searxng")
             && field "outcome" record = Some (`String "fail"))
           records);
      assert
        (List.exists
           (fun record -> field "mode" record = Some (`String "provider"))
           records))

let test_result_limit_validation () =
  List.iter
    (fun result_limit ->
      match Web.execute_with_limit ~result_limit ~query:"q" with
      | Error error -> assert (contains error "between 1 and 20")
      | Ok _ -> failwith "invalid result limit was accepted")
    [0; -1; 21]

(* Hermetic helper tests run first so they are exercised even where the
   network/reranker-dependent tests cannot run. *)
let () =
  Test_support.run_tests
    [ test_truncate;
      test_search_handle_restoration;
      test_endpoint_error_paths;
      test_web_search;
      test_command_provider;
      test_command_provider_with_rerank_endpoint;
      test_web_search_uses_rerank_endpoint;
      test_web_search_reranker_fallback;
      test_long_output;
      test_endpoint_join;
      test_domain_filter;
      test_curl_config_escaping;
      test_status_error_bounds;
      test_kagi_response_bound;
      test_searxng_endpoint_failure_recorded;
      test_result_limit_validation ];
  print_endline "test_web: ok"
