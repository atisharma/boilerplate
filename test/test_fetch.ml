module Fetch = Boilerplate.Fetch
module Tools = Boilerplate.Tools
module Model = Boilerplate.Model
module Tool = Boilerplate.Tool
module Search_store = Boilerplate.Search_store

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-fetch-test" "" in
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

let test_fetch_content () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let response = Filename.concat directory "response.html" in
      write response "<html><body><h1>Example</h1><p>Hello world</p></body></html>";
      let curl = Filename.concat directory "fake-curl" in
      let args_log = Filename.concat directory "args.log" in
      write curl
        "#!/bin/sh\nout=\nargs=\"$@\"\n: > \"$CURL_ARGS_LOG\"\nfor arg in \"$args\"; do printf '%s\\n' \"$arg\" >> \"$CURL_ARGS_LOG\"; done\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_RESPONSE_FILE" response;
      Unix.putenv "CURL_ARGS_LOG" args_log;
      let output = ok (Fetch.execute ~url:"https://93.184.216.34") in
      assert (contains output.Tool.stdout "Example");
      assert (contains output.Tool.stdout "Hello world");
      assert (contains output.Tool.stdout "Response ID:");
      let args = read args_log in
      assert (contains args "--resolve");
      assert (contains args "--max-redirs");
      assert (not (contains args "--proto-redir"));
      assert (not (contains output.Tool.stdout "<html>"));
      let detailed = ok (Fetch.execute_detailed ~url:"https://93.184.216.34") in
      assert (contains detailed.output.Tool.stdout "Response ID:");
      assert (contains detailed.text "Hello world");
      (match detailed.response_id with
       | Some id ->
         let execute fields =
           Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "retained-fetch"; name = "fetch_content";
                     arguments = `Assoc (("responseId", `String id) :: fields) }
         in
         let retained = ok (execute []) in
         assert (retained.Tool.stdout = detailed.text);
         let page = ok (execute ["offset", `Int 0; "limit", `Int 5]) in
         assert
           (page.Tool.stdout =
            Search_store.slice ~text:detailed.text ~offset:0 ~limit:(Some 5));
         let unlimited = ok (execute ["offset", `Int 6; "limit", `Int 0]) in
         assert
           (unlimited.Tool.stdout =
            Search_store.slice ~text:detailed.text ~offset:6 ~limit:(Some 0));
         let found = ok (execute ["findText", `String "HELLO"]) in
         assert (contains found.Tool.stdout "Hello");
         let exact =
           ok
             (execute
                ["findText", `String "HELLO"; "findMode", `String "exact"])
         in
         assert (exact.Tool.stdout = "Content not found.")
       | None -> failwith "detailed fetch result has no response ID");
      let details = Yojson.Basic.to_string (Fetch.details detailed) in
      assert (contains details "\"responseId\"");
      assert (contains details "\"urls\"");
      assert (contains details "Hello world");
      let detailed_many =
        Fetch.execute_many_detailed
          ~urls:["https://93.184.216.34"; "file:///etc/passwd"]
      in
      assert (List.length detailed_many = 2);
      (match (List.nth detailed_many 0).output with
       | Ok detailed -> (
         match detailed.response_id with
         | Some _ -> ()
         | None -> failwith "multi detailed fetch has no response ID")
       | Error _ -> failwith "valid detailed fetch failed");
      (match (List.nth detailed_many 1).output with
       | Error _ -> ()
       | Ok _ -> failwith "invalid detailed fetch was accepted");
      let many_details = Yojson.Basic.to_string (Fetch.details_for_results detailed_many) in
      assert (contains many_details "file:///etc/passwd");
      assert (contains many_details "\"error\"");
      let combined =
        Yojson.Basic.to_string
          (Fetch.combined_details_for_results ~query:"combined" detailed_many)
      in
      assert (contains combined "\"responseId\":\"");
      assert (not (contains combined "\"responseId\":null"));
      assert (contains combined "Hello world");
      (match Yojson.Basic.from_string combined with
       | `Assoc fields -> (
         match List.assoc_opt "responseId" fields with
         | Some (`String id) -> (
           let path =
             Filename.concat (Filename.concat directory "cache") (id ^ ".json")
           in
           match Yojson.Basic.from_string (read path) with
           | `Assoc entry_fields ->
             assert
               (List.assoc_opt "url" entry_fields =
                Some (`String "https://93.184.216.34"))
           | _ -> failwith "combined cache entry was not an object")
         | _ -> failwith "combined fetch has no response ID")
       | _ -> failwith "combined details were not an object");
      let partial =
        ok
          (Fetch.execute_many
             ~urls:["https://93.184.216.34"; "file:///etc/passwd"])
      in
      assert (partial.Tool.exit_code = 0);
      assert (contains partial.Tool.stderr "file:///etc/passwd");
      let multi =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "multi-fetch"; name = "fetch_content";
                     arguments =
                       `Assoc
                         ["urls",
                          `List
                            [`String "https://93.184.216.34";
                             `String "https://93.184.216.35"]] })
      in
      assert (contains multi.Tool.stdout "URL: https://93.184.216.34");
      assert (contains multi.Tool.stdout "URL: https://93.184.216.35");
      assert (contains multi.Tool.stdout "Example");
      let string_multi =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "string-fetch"; name = "fetch_content";
                     arguments =
                       `Assoc
                         ["urls",
                          `String
                            "[\"https://93.184.216.34\",\"https://93.184.216.35\"]"] })
      in
      assert (contains string_multi.Tool.stdout "URL: https://93.184.216.35");
      let url_array =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:{ Model.argument_error = None; Model.id = "url-array"; name = "fetch_content";
                     arguments =
                       `Assoc
                         ["url",
                          `String
                            "[\"https://93.184.216.34\",\"https://93.184.216.35\"]"] })
      in
      assert (contains url_array.Tool.stdout "URL: https://93.184.216.34");
      assert (contains url_array.Tool.stdout "URL: https://93.184.216.35");
      (match Fetch.execute_many ~urls:[] with
       | Error _ -> ()
       | Ok _ -> failwith "empty URL list was accepted");
      (match Fetch.execute ~url:"file:///etc/passwd" with
       | Error _ -> ()
       | Ok _ -> failwith "non-HTTP fetch URL was accepted");
      (match Fetch.execute ~url:"http://127.0.0.1/" with
       | Error _ -> ()
       | Ok _ -> failwith "loopback fetch URL was accepted");
      (match Fetch.execute ~url:"http://169.254.169.254/" with
       | Error _ -> ()
       | Ok _ -> failwith "link-local fetch URL was accepted");
      (match Fetch.execute ~url:"http://93.184.216.34:abc/" with
       | Error _ -> ()
       | Ok _ -> failwith "non-numeric fetch port was accepted");
      (match Fetch.execute ~url:"http://93.184.216.34:/" with
       | Error _ -> ()
       | Ok _ -> failwith "empty fetch port was accepted");
      (match Fetch.execute ~url:"http://93.184.216.34:99999/" with
       | Error _ -> ()
       | Ok _ -> failwith "out-of-range fetch port was accepted");
      (match Fetch.execute ~url:"http://93.184.216.34:0/" with
       | Error _ -> ()
       | Ok _ -> failwith "zero fetch port was accepted");
      (match Fetch.execute ~url:"http://93.184.216.34:-1/" with
       | Error _ -> ()
       | Ok _ -> failwith "negative fetch port was accepted");
      (match Fetch.execute ~url:"http://::1:80/" with
       | Error _ -> ()
       | Ok _ -> failwith "unbracketed IPv6 fetch URL was accepted");
      (match Fetch.execute ~url:"http://user@93.184.216.34/" with
       | Error _ -> ()
       | Ok _ -> failwith "fetch userinfo was accepted");
      (match Fetch.execute ~url:"http://[::1]:80/" with
       | Error _ -> ()
       | Ok _ -> failwith "IPv6 fetch URL was accepted");
      write response (String.make 5_242_881 ' ');
      (match Fetch.execute ~url:"https://93.184.216.34" with
       | Error _ -> ()
       | Ok _ -> failwith "oversized fetch was accepted");
      write response "<html><body><h1>Example</h1><p>Hello world</p></body></html>";
      let cache_file = Filename.concat directory "not-a-directory" in
      write cache_file "x";
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" cache_file;
      let output = ok (Fetch.execute ~url:"https://93.184.216.34") in
      assert (not (contains output.Tool.stdout "Response ID:")))

let test_fetch_url_validation () =
  with_temp_dir (fun directory ->
      let response = Filename.concat directory "response.html" in
      write response "<html><body><p>Hello</p></body></html>";
      let invoked = Filename.concat directory "curl-invoked" in
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\n: > \"$CURL_INVOKED\"\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_RESPONSE_FILE" response;
      Unix.putenv "CURL_INVOKED" invoked;
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let expect_error url fragment =
        match Fetch.execute ~url with
        | Error error ->
          assert (contains error fragment)
        | Ok _ -> failwith ("fetch accepted URL: " ^ url)
      in
      expect_error "" "fetch URL is empty";
      expect_error "ftp://93.184.216.34/" "fetch URL must use http or https";
      expect_error "93.184.216.34" "fetch URL must use http or https";
      expect_error "http:///path" "fetch URL has an empty host";
      expect_error "http://user@93.184.216.34/" "fetch URL must not contain userinfo";
      expect_error "http://[::1]/" "IPv6 fetch URLs are not supported";
      expect_error "http://93.184.216.34:0/" "fetch URL has an invalid port";
      expect_error "http://93.184.216.34:65536/" "fetch URL has an invalid port";
      List.iter
        (fun url ->
          expect_error url "fetch host resolves to a non-public address")
        ["http://127.0.0.1/"; "http://10.0.0.1/"; "http://172.16.0.1/";
         "http://192.168.1.1/"; "http://169.254.169.254/"; "http://100.64.0.1/";
         "http://224.0.0.1/"; "http://192.0.2.1/"; "http://198.51.100.1/";
         "http://203.0.113.1/"; "http://192.0.0.1/"; "http://192.31.196.1/";
         "http://192.52.193.1/"; "http://192.88.99.1/";
         "http://192.175.48.1/"; "http://192.12.109.1/";
         "http://198.18.0.1/"; "http://198.19.255.255/"];
      assert (not (Sys.file_exists invoked));
      (* A public address passes validation and reaches curl. *)
      let output = ok (Fetch.execute ~url:"https://93.184.216.34:8443/") in
      assert (contains output.Tool.stdout "Hello");
      assert (Sys.file_exists invoked))

let test_hidden_unicode_fetch_and_details () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let payload = "\xF3\xA0\x81\x8F" in
      let response = Filename.concat directory "response.html" in
      write response
        ("<html><body><p>before" ^ payload ^ "after</p></body></html>");
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncp \"$CURL_RESPONSE_FILE\" \"$out\"\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "CURL_RESPONSE_FILE" response;
      let detailed = ok (Fetch.execute_detailed ~url:"https://93.184.216.34") in
      assert (contains detailed.text "beforeafter");
      assert (not (contains detailed.text payload));
      assert (contains detailed.output.Tool.stderr "tag-block count=1");
      assert (contains detailed.output.Tool.stderr "offsets=");
      let details = Yojson.Basic.to_string (Fetch.details detailed) in
      assert (contains details "diagnostics");
      assert (contains details "tag-block");
      match detailed.response_id with
      | None -> failwith "hidden fetch was not retained"
      | Some id ->
        let retained =
          ok
            (Tools.execute ~session_dir:directory ~id:"demo"
               ~call:
                 { Model.argument_error = None; Model.id = "retained";
                   name = "fetch_content";
                   arguments = `Assoc [ "responseId", `String id ] })
        in
        assert (contains retained.Tool.stdout "beforeafter");
        assert (not (contains retained.Tool.stdout payload)))

let () =
  Test_support.run_tests
    [ test_fetch_content; test_fetch_url_validation;
      test_hidden_unicode_fetch_and_details ];
  print_endline "test_fetch: ok"
