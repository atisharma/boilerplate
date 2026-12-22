module Search_store = Ocaml_agent.Search_store

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-search-store" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let test_cache_round_trip_and_views () =
  with_temp_dir (fun directory ->
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" (Filename.concat directory "cache");
      let search_id = ok (Search_store.save_search ~query:"q" ~text:"hello") in
      assert (ok (Search_store.load_search ~id:search_id) = "hello");
      assert (ok (Search_store.load_retained ~id:search_id) = "hello");
      let fetch_id = ok (Search_store.save_fetch ~url:"https://example.com" ~text:"alpha beta gamma") in
      assert (ok (Search_store.load_fetch ~id:fetch_id) = "alpha beta gamma");
      assert (ok (Search_store.load_retained ~id:fetch_id) = "alpha beta gamma");
      let temporary_files =
        Sys.readdir (Filename.concat directory "cache")
        |> Array.to_list
        |> List.filter (fun name -> Filename.check_suffix name ".tmp")
      in
      assert (temporary_files = []);
      assert (Search_store.slice ~text:"alpha beta gamma" ~offset:1 ~limit:(Some 3) = "lph");
      assert (Search_store.slice ~text:"alpha beta gamma" ~offset:0 ~limit:(Some 0)
              = "alpha beta gamma");
      assert (Search_store.slice ~text:"alpha beta gamma" ~offset:6 ~limit:(Some 0)
              = "beta gamma");
      assert (contains
                (Search_store.find ~text:"alpha beta gamma" ~needle:"BETA"
                   ~case_insensitive:true ~offset:0 ~limit:None)
                "beta");
      assert (contains
                (Search_store.find ~text:"alpha beta gamma" ~needle:"BETA"
                   ~case_insensitive:true ~offset:0 ~limit:(Some 0))
                "beta");
      assert (Search_store.find ~text:"alpha beta gamma" ~needle:"BETA"
                ~case_insensitive:false ~offset:0 ~limit:None = "Content not found.");
      assert (Search_store.find ~text:"alpha beta gamma" ~needle:"beta"
                ~case_insensitive:true ~offset:10 ~limit:(Some 5) = "Content not found.");
      assert (ok (Search_store.case_insensitive_of_mode (Some "exact")) = false);
      assert (ok (Search_store.case_insensitive_of_mode None) = true);
      (match Search_store.case_insensitive_of_mode (Some "invalid") with
       | Error _ -> ()
       | Ok _ -> failwith "invalid findMode was accepted");
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE"
        (Filename.concat directory "missing/parents/cache");
      let nested_id = ok (Search_store.save_search ~query:"nested" ~text:"nested text") in
      assert (ok (Search_store.load_search ~id:nested_id) = "nested text");
      match Search_store.load_search ~id:"../secret" with
      | Error _ -> ()
      | Ok _ -> failwith "cache traversal was accepted")

let test_fetch_retention_and_truncation () =
  with_temp_dir (fun directory ->
      let cache = Filename.concat directory "cache" in
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" cache;
      let first_id = ok (Search_store.save_fetch ~url:"https://first.example" ~text:"first") in
      for index = 1 to 64 do
        let _ = ok (Search_store.save_fetch ~url:("https://example.com/" ^ string_of_int index) ~text:"x") in
        ()
      done;
      assert (Array.length (Sys.readdir cache) = 64);
      (match Search_store.load_fetch ~id:first_id with
       | Error _ -> ()
       | Ok _ -> failwith "oldest fetch entry was retained");
      let large_id =
        ok (Search_store.save_fetch ~url:"https://large.example" ~text:(String.make 500001 'a'))
      in
      assert (String.length (ok (Search_store.load_fetch ~id:large_id)) = 500000))

let expect_load_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let write_entry directory id json =
  let path = Filename.concat (Filename.concat directory "cache") (id ^ ".json") in
  let channel = open_out_bin path in
  output_string channel json;
  close_out channel

let test_load_validation () =
  with_temp_dir (fun directory ->
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" (Filename.concat directory "cache");
      let search_id = ok (Search_store.save_search ~query:"q" ~text:"hello") in
      let fetch_id = ok (Search_store.save_fetch ~url:"https://example.com" ~text:"body") in
      expect_load_error "invalid cache ID" (Search_store.load_search ~id:"");
      expect_load_error "invalid cache ID" (Search_store.load_search ~id:"a/b");
      expect_load_error "invalid cache ID" (Search_store.load_search ~id:"a.b");
      expect_load_error "invalid cache ID" (Search_store.load_retained ~id:"a.b");
      expect_load_error "missing.json" (Search_store.load_retained ~id:"missing");
      expect_load_error "cache entry kind, ID, or text is invalid"
        (Search_store.load_fetch ~id:search_id);
      expect_load_error "cache entry kind, ID, or text is invalid"
        (Search_store.load_search ~id:fetch_id);
      write_entry directory "wrong-id"
        "{\"id\":\"other\",\"kind\":\"search\",\"query\":\"q\",\"text\":\"x\"}";
      expect_load_error "cache entry kind, ID, or text is invalid"
        (Search_store.load_search ~id:"wrong-id");
      expect_load_error "cache entry kind, ID, or text is invalid"
        (Search_store.load_retained ~id:"wrong-id");
      write_entry directory "unknown-kind"
        "{\"id\":\"unknown-kind\",\"kind\":\"other\",\"query\":\"q\",\"text\":\"x\"}";
      expect_load_error "cache entry kind, ID, or text is invalid"
        (Search_store.load_retained ~id:"unknown-kind");
      write_entry directory "no-query"
        "{\"id\":\"no-query\",\"kind\":\"search\",\"text\":\"x\"}";
      expect_load_error "cache entry metadata is invalid"
        (Search_store.load_search ~id:"no-query");
      expect_load_error "cache entry metadata is invalid"
        (Search_store.load_retained ~id:"no-query");
      write_entry directory "no-url"
        "{\"id\":\"no-url\",\"kind\":\"fetch\",\"text\":\"x\"}";
      expect_load_error "cache entry metadata is invalid"
        (Search_store.load_fetch ~id:"no-url");
      expect_load_error "cache entry metadata is invalid"
        (Search_store.load_retained ~id:"no-url");
      write_entry directory "not-object" "42";
      expect_load_error "cache entry must be an object"
        (Search_store.load_search ~id:"not-object");
      expect_load_error "cache entry must be an object"
        (Search_store.load_retained ~id:"not-object");
      write_entry directory "broken" "not json";
      expect_load_error "Invalid token" (Search_store.load_search ~id:"broken");
      expect_load_error "Invalid token" (Search_store.load_retained ~id:"broken"))

let test_slice_and_find_edges () =
  (* Offsets beyond the end and negative offsets clamp instead of failing. *)
  assert (Search_store.slice ~text:"abc" ~offset:10 ~limit:None = "");
  assert (Search_store.slice ~text:"abc" ~offset:(-1) ~limit:(Some 2) = "ab");
  assert (Search_store.slice ~text:"abc" ~offset:3 ~limit:(Some 5) = "");
  (* UTF-8 boundaries are not split: a limit landing on a continuation
     byte backs up to the character boundary. *)
  let text = "\xc3\xa9x" in
  assert (String.length text = 3);
  assert (Search_store.slice ~text ~offset:0 ~limit:(Some 1) = "");
  assert (Search_store.slice ~text ~offset:0 ~limit:(Some 2) = "\xc3\xa9");
  (* Empty needles never match. *)
  assert (Search_store.find ~text:"abc" ~needle:"" ~case_insensitive:true ~offset:0
            ~limit:None = "Content not found.");
  (* Matches return a window around the hit, not the whole text. *)
  let long_text = String.make 1000 'x' ^ "needle" ^ String.make 1000 'y' in
  let window =
    Search_store.find ~text:long_text ~needle:"needle" ~case_insensitive:false
      ~offset:0 ~limit:None
  in
  assert (String.length window = 700);
  assert (contains window "needle")

let test_prune_keeps_search_entries () =
  with_temp_dir (fun directory ->
      let cache = Filename.concat directory "cache" in
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" cache;
      let search_id = ok (Search_store.save_search ~query:"keep" ~text:"search body") in
      for index = 1 to 65 do
        let _ =
          ok (Search_store.save_fetch ~url:("https://example.com/" ^ string_of_int index)
                ~text:"x")
        in
        ()
      done;
      assert (ok (Search_store.load_search ~id:search_id) = "search body"))

let test_prune_skips_symlinks_and_malformed_entries () =
  with_temp_dir (fun directory ->
      let cache = Filename.concat directory "cache" in
      Unix.putenv "OCAML_AGENT_SEARCH_CACHE" cache;
      let _ = ok (Search_store.save_fetch ~url:"https://example.com/0" ~text:"x") in
      let target = Filename.concat directory "target.json" in
      let target_json = "{\"kind\":\"fetch\",\"text\":\"target\"}" in
      let channel = open_out_bin target in
      output_string channel target_json;
      close_out channel;
      Unix.utimes target 0.0 0.0;
      let link = Filename.concat cache "link.json" in
      Unix.symlink target link;
      let broken = Filename.concat cache "broken.json" in
      let channel = open_out_bin broken in
      output_string channel "not json";
      close_out channel;
      for index = 1 to 63 do
        let _ =
          ok
            (Search_store.save_fetch
               ~url:("https://example.com/" ^ string_of_int index) ~text:"x")
        in
        ()
      done;
      let _ = ok (Search_store.save_fetch ~url:"https://example.com/new" ~text:"x") in
      assert (Sys.file_exists link);
      let channel = open_in_bin target in
      let retained_target =
        Fun.protect
          ~finally:(fun () -> close_in channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      assert (retained_target = target_json);
      let names =
        Sys.readdir cache |> Array.to_list
        |> List.filter (fun name ->
               Filename.check_suffix name ".json"
               && name <> "broken.json" && name <> "link.json")
      in
      assert (List.length names = 64))

let () =
  test_cache_round_trip_and_views ();
  test_fetch_retention_and_truncation ();
  test_load_validation ();
  test_slice_and_find_edges ();
  test_prune_keeps_search_entries ();
  test_prune_skips_symlinks_and_malformed_entries ();
  print_endline "test_search_store: ok"
