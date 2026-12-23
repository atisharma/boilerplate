module Stats = Boilerplate.Search_stats

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-stats" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let write path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let assert_timestamp_field fields =
  match List.assoc_opt "ts" fields with
  | Some (`String text) ->
    assert (String.length text = 20);
    assert (String.sub text 4 1 = "-");
    assert (String.sub text 7 1 = "-");
    assert (String.sub text 10 1 = "T");
    assert (String.sub text 13 1 = ":");
    assert (String.sub text 16 1 = ":");
    assert (String.sub text 19 1 = "Z")
  | _ -> failwith "timestamp is missing or is not a string"

let test_creates_parent_directories () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "nested/stats.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" path;
      Stats.record_attempt ~engine:"test" ~outcome:"answer" ~results:1 ~ms:5;
      let text = read path in
      assert (contains text "\"engine\":\"test\"");
      assert (contains text "\"ms\":5"))

let test_attempt_record_has_timestamp () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "attempts.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" path;
      Stats.record_attempt ~engine:"test" ~outcome:"answer" ~results:1 ~ms:5;
      match Yojson.Basic.from_string (read path) with
      | `Assoc fields ->
        assert_timestamp_field fields;
        assert (List.assoc_opt "engine" fields = Some (`String "test"))
      | _ -> failwith "attempt record was not an object")

let test_record_search_creates_parent_directories () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "nested/search.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" path;
      Stats.record_search ~mode:"chain" ~ok:true ~winner:(Some "mwmbl") ~results:1
        ~attempts:[];
      let text = read path in
      assert (contains text "\"mode\":\"chain\"");
      assert (contains text "\"winner\":\"mwmbl\"");
      assert (contains text "\"attempts\":[]"))

let test_record_search_fields () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "search.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" path;
      Stats.record_search ~mode:"provider" ~ok:false ~winner:None ~results:2
        ~attempts:[{ Stats.engine = "mwmbl"; outcome = "fail"; results = 0; ms = 12 }];
      match Yojson.Basic.from_string (read path) with
      | `Assoc fields ->
        assert_timestamp_field fields;
        assert (List.assoc_opt "mode" fields = Some (`String "provider"));
        assert (List.assoc_opt "ok" fields = Some (`Bool false));
        assert (List.assoc_opt "winner" fields = Some `Null);
        assert (List.assoc_opt "results" fields = Some (`Int 2));
        (match List.assoc_opt "attempts" fields with
         | Some (`List [`Assoc attempt]) ->
           assert (List.assoc_opt "engine" attempt = Some (`String "mwmbl"));
           assert (List.assoc_opt "outcome" attempt = Some (`String "fail"));
           assert (List.assoc_opt "results" attempt = Some (`Int 0));
           assert (List.assoc_opt "ms" attempt = Some (`Int 12));
           assert (List.assoc_opt "ts" attempt = None)
         | _ -> failwith "attempt details were not retained")
      | _ -> failwith "search record was not an object")

let test_write_failure_is_best_effort () =
  with_temp_dir (fun directory ->
      let parent = Filename.concat directory "not-a-directory" in
      write parent "x";
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat parent "stats.jsonl");
      Stats.record_attempt ~engine:"test" ~outcome:"answer" ~results:1 ~ms:5;
      assert (read parent = "x"))

let test_records_append_and_preserve_attempt_order () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "stats.jsonl" in
      Unix.putenv "SEARCH_STATS_PATH" path;
      Stats.record_attempt ~engine:"first" ~outcome:"ok" ~results:1 ~ms:1;
      Stats.record_attempt ~engine:"second" ~outcome:"fail" ~results:0 ~ms:2;
      Stats.record_search ~mode:"chain" ~ok:false ~winner:None ~results:3
        ~attempts:
          [ { Stats.engine = "mwmbl"; outcome = "ok"; results = 2; ms = 10 };
            { Stats.engine = "mojeek"; outcome = "fail"; results = 0; ms = 20 } ];
      let lines =
        read path |> String.split_on_char '\n' |> List.filter (fun line -> line <> "")
      in
      assert (List.length lines = 3);
      let first = Yojson.Basic.from_string (List.nth lines 0) in
      let second = Yojson.Basic.from_string (List.nth lines 1) in
      let third = Yojson.Basic.from_string (List.nth lines 2) in
      let engine_of record =
        match record with
        | `Assoc fields -> List.assoc "engine" fields
        | _ -> failwith "record was not an object"
      in
      assert (engine_of first = `String "first");
      assert (engine_of second = `String "second");
      (match third with
       | `Assoc fields -> (
         match List.assoc_opt "attempts" fields with
         | Some (`List [`Assoc mwmbl; `Assoc mojeek]) ->
           assert (List.assoc "engine" mwmbl = `String "mwmbl");
           assert (List.assoc "engine" mojeek = `String "mojeek")
         | _ -> failwith "attempt order was not preserved")
       | _ -> failwith "search record was not an object"))

let () =
  test_creates_parent_directories ();
  test_attempt_record_has_timestamp ();
  test_record_search_creates_parent_directories ();
  test_record_search_fields ();
  test_write_failure_is_best_effort ();
  test_records_append_and_preserve_attempt_order ();
  print_endline "test_search_stats: ok"
