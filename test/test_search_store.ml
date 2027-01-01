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
  let path = Filename.temp_file "boilerplate-search-store" "" in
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
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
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
                ~case_insensitive:true ~offset:10 ~limit:(Some 5)
              = "No matches in requested range (offset 10, total 1).");
      assert (ok (Search_store.case_insensitive_of_mode (Some "exact")) = false);
      assert (ok (Search_store.case_insensitive_of_mode None) = true);
      (match Search_store.case_insensitive_of_mode (Some "invalid") with
       | Error _ -> ()
       | Ok _ -> failwith "invalid findMode was accepted");
      Unix.putenv "BOILERPLATE_SEARCH_CACHE"
        (Filename.concat directory "missing/parents/cache");
      let nested_id = ok (Search_store.save_search ~query:"nested" ~text:"nested text") in
      assert (ok (Search_store.load_search ~id:nested_id) = "nested text");
      match Search_store.load_search ~id:"../secret" with
      | Error _ -> ()
      | Ok _ -> failwith "cache traversal was accepted")

let test_fetch_retention_and_truncation () =
  with_temp_dir (fun directory ->
      let cache = Filename.concat directory "cache" in
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" cache;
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
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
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
  (* Search covers the entire retained text, independent of pagination. *)
  let long_text = String.make 1000 'x' ^ "needle" ^ String.make 1000 'y' in
  let found =
    Search_store.find ~text:long_text ~needle:"needle" ~case_insensitive:false
      ~offset:0 ~limit:(Some 1)
  in
  assert (contains found "Showing matches 1-1 of 1.");
  assert (contains found "position 1000: needle");
  assert (contains found "context: ...");
  assert (String.length found < 1000);
  let page_text = "abcde needle" in
  let crossed =
    Search_store.find ~text:page_text ~needle:"needle" ~case_insensitive:false
      ~offset:0 ~limit:(Some 1)
  in
  assert (contains crossed "position 6: needle");
  (* Multiple matches are ordered by 0-based Unicode character position, and
     offset/limit page over matches rather than source text. *)
  let repeated = "alpha beta alpha gamma alpha" in
  let all =
    Search_store.find ~text:repeated ~needle:"ALPHA" ~case_insensitive:true
      ~offset:0 ~limit:None
  in
  assert (contains all "Showing matches 1-3 of 3.");
  assert (contains all "[1] position 0: alpha");
  assert (contains all "[2] position 11: alpha");
  assert (contains all "[3] position 23: alpha");
  let second =
    Search_store.find ~text:repeated ~needle:"alpha" ~case_insensitive:false
      ~offset:1 ~limit:(Some 1)
  in
  assert (contains second "Showing matches 2-2 of 3.");
  assert (contains second "[2] position 11: alpha");
  assert (not (contains second "[1] position 0:"));
  assert
    (Search_store.find ~text:repeated ~needle:"alpha" ~case_insensitive:false
       ~offset:5 ~limit:None
     = "No matches in requested range (offset 5, total 3).");
  assert
    (contains
       (Search_store.find ~text:repeated ~needle:"alpha" ~case_insensitive:false
          ~offset:0 ~limit:(Some 1))
       "Showing matches 1-1 of 3.");
  (* Exact mode is case-sensitive; case-insensitive mode preserves source
     casing in the returned match and accepts overlapping matches. *)
  assert (Search_store.find ~text:"Alpha" ~needle:"alpha" ~case_insensitive:false
            ~offset:0 ~limit:None = "Content not found.");
  let case_insensitive =
    Search_store.find ~text:"Alpha" ~needle:"alpha" ~case_insensitive:true
      ~offset:0 ~limit:None
  in
  assert (contains case_insensitive "position 0: Alpha");
  let overlapping =
    Search_store.find ~text:"aaaa" ~needle:"aa" ~case_insensitive:false
      ~offset:0 ~limit:None
  in
  assert (contains overlapping "Showing matches 1-3 of 3.");
  assert (contains overlapping "[1] position 0: aa");
  assert (contains overlapping "[2] position 1: aa");
  assert (contains overlapping "[3] position 2: aa");
  (* Matches at boundaries and adjacent to newlines are reported with escaped
     one-line context; positions count Unicode scalars, not bytes. *)
  let newline_text = "start\nmiddle end" in
  let beginning =
    Search_store.find ~text:newline_text ~needle:"start" ~case_insensitive:false
      ~offset:0 ~limit:None
  in
  assert (contains beginning "position 0: start");
  let newline_match =
    Search_store.find ~text:newline_text ~needle:"\n" ~case_insensitive:false
      ~offset:0 ~limit:None
  in
  assert (contains newline_match "position 5: \\n");
  assert (contains newline_match "context: start\\nmiddle end");
  let ending =
    Search_store.find ~text:newline_text ~needle:"end" ~case_insensitive:false
      ~offset:0 ~limit:None
  in
  assert (contains ending "position 13: end");
  let unicode_text = "caf\xc3\xa9 alpha" in
  let unicode_match =
    Search_store.find ~text:unicode_text ~needle:"alpha" ~case_insensitive:false
      ~offset:0 ~limit:None
  in
  assert (contains unicode_match "position 5: alpha");
  (* Context escaping covers tabs, carriage returns, backslashes, and DEL. *)
  let escaped_text = "a\tb\rc\\d\x7fneedle" in
  let escaped_match =
    Search_store.find ~text:escaped_text ~needle:"needle"
      ~case_insensitive:false ~offset:0 ~limit:None
  in
  assert
    (contains escaped_match
       "context: a\\tb\\rc\\\\d\\x7Fneedle");
  (* Context start aligns forward across a UTF-8 boundary, never including
     more than 200 preceding bytes. *)
  let four_byte_char = "\xF0\x9F\x98\x80" in
  let context_text = four_byte_char ^ String.make 199 'x' ^ "needle" in
  let context_match =
    Search_store.find ~text:context_text ~needle:"needle"
      ~case_insensitive:false ~offset:0 ~limit:None
  in
  assert
    (contains context_match
       ("context: ..." ^ String.make 199 'x' ^ "needle"));
  (* Large match sets are paginated and bounded, with a continuation offset. *)
  let many_text = String.make 5000 'a' in
  let capped =
    Search_store.find ~text:many_text ~needle:"a" ~case_insensitive:false
      ~offset:0 ~limit:None
  in
  assert (String.length capped <= 65_536);
  assert (contains capped "Showing matches 1-50 of 5000.");
  assert
    (contains capped
       "Output truncated after match 50 of 5000; use offset 50 to continue.");
  let next_page =
    Search_store.find ~text:many_text ~needle:"a" ~case_insensitive:false
      ~offset:50 ~limit:(Some 2)
  in
  assert (contains next_page "Showing matches 51-52 of 5000.");
  assert (contains next_page "[51] position 50: a");
  (* The byte cap also bounds output when escaped context is large. *)
  let tabbed_text =
    String.make 300 '\t' ^ "x" ^ String.make 800 '\t'
  in
  let byte_capped =
    Search_store.find ~text:tabbed_text ~needle:"\t"
      ~case_insensitive:false ~offset:300 ~limit:None
  in
  assert (String.length byte_capped <= 65_536);
  let header_end =
    match String.index_opt byte_capped '\n' with
    | Some index -> index
    | None -> String.length byte_capped
  in
  let header = String.sub byte_capped 0 header_end in
  let prefix = "Showing matches " in
  assert (String.starts_with ~prefix header);
  let rest =
    String.sub header (String.length prefix)
      (String.length header - String.length prefix)
  in
  let dash = String.index rest '-' in
  let first = int_of_string (String.sub rest 0 dash) in
  let after_dash =
    String.sub rest (dash + 1) (String.length rest - dash - 1)
  in
  let last =
    int_of_string
      (String.sub after_dash 0 (String.index after_dash ' '))
  in
  assert (first = 301);
  assert (last < 350);
  assert
    (contains byte_capped
       (Printf.sprintf
          "Output truncated after match %d of 1100; use offset %d to continue."
          last last));
  let next_page =
    Search_store.find ~text:tabbed_text ~needle:"\t"
      ~case_insensitive:false ~offset:last ~limit:(Some 1)
  in
  assert
    (contains next_page
       (Printf.sprintf "Showing matches %d-%d of 1100." (last + 1)
          (last + 1)));
  assert
    (contains next_page
       (Printf.sprintf "[%d] position %d:" (last + 1) (last + 1)));
  (* Malformed UTF-8 on continuation bytes cannot panic context extraction. *)
  let malformed = String.make 1000 '\x80' in
  let malformed_match =
    Search_store.find ~text:malformed ~needle:"\x80"
      ~case_insensitive:false ~offset:0 ~limit:(Some 2)
  in
  assert (contains malformed_match "Showing matches 1-2 of 1000.");
  let malformed_long =
    Search_store.find ~text:malformed
      ~needle:(String.make 250 '\x80') ~case_insensitive:false
      ~offset:1 ~limit:(Some 1)
  in
  assert (contains malformed_long "Showing matches 2-2 of 751.");
  (* Very long matched text is clipped in display with an ellipsis. *)
  let long_needle = String.make 250 'x' in
  let long_match =
    Search_store.find ~text:long_needle ~needle:long_needle
      ~case_insensitive:false ~offset:0 ~limit:None
  in
  assert (contains long_match ("position 0: " ^ String.make 200 'x' ^ "..."))

let test_prune_keeps_search_entries_below_limit () =
  with_temp_dir (fun directory ->
      let cache = Filename.concat directory "cache" in
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" cache;
      let search_id = ok (Search_store.save_search ~query:"keep" ~text:"search body") in
      for index = 1 to 65 do
        let _ =
          ok (Search_store.save_fetch ~url:("https://example.com/" ^ string_of_int index)
                ~text:"x")
        in
        ()
      done;
      assert (ok (Search_store.load_search ~id:search_id) = "search body"))

let test_prune_keeps_newest_search_entries () =
  with_temp_dir (fun directory ->
      let cache = Filename.concat directory "cache" in
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" cache;
      let fetch_id =
        ok
          (Search_store.save_fetch ~url:"https://example.com/keep"
             ~text:"fetch body")
      in
      let search_ids =
        List.init 66 (fun index ->
            let id =
              ok
                (Search_store.save_search ~query:("q" ^ string_of_int index)
                   ~text:("search " ^ string_of_int index))
            in
            let path = Filename.concat cache (id ^ ".json") in
            let stamp = float_of_int (1000 + index) in
            Unix.utimes path stamp stamp;
            id)
      in
      let last = ok (Search_store.save_search ~query:"last" ~text:"last search") in
      let evicted = List.filteri (fun index _ -> index < 3) search_ids in
      let retained = List.filteri (fun index _ -> index >= 3) search_ids in
      List.iter
        (fun id ->
          assert (
            match Search_store.load_search ~id with
            | Error _ -> true
            | Ok _ -> false))
        evicted;
      List.iteri
        (fun index id ->
          assert (ok (Search_store.load_search ~id) = "search " ^ string_of_int (index + 3)))
        retained;
      assert (ok (Search_store.load_search ~id:last) = "last search");
      assert (ok (Search_store.load_fetch ~id:fetch_id) = "fetch body");
      let count kind =
        Sys.readdir cache |> Array.to_list
        |> List.filter (fun name -> Filename.check_suffix name ".json")
        |> List.filter (fun name ->
               match Boilerplate.Util.read_text (Filename.concat cache name) with
               | Error _ -> false
               | Ok text -> (
                 match Yojson.Basic.from_string text with
                 | `Assoc fields ->
                   List.assoc_opt "kind" fields = Some (`String kind)
                 | _ -> false))
        |> List.length
      in
      assert (count "search" = 64);
      assert (count "fetch" = 1))

let test_prune_skips_symlinks_and_malformed_entries () =
  with_temp_dir (fun directory ->
      let cache = Filename.concat directory "cache" in
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" cache;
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

let test_directory_defaults () =
  let saved name = Sys.getenv_opt name in
  let restore name = function
    | Some value -> Unix.putenv name value
    | None -> Unix.putenv name ""
  in
  let search_cache = saved "BOILERPLATE_SEARCH_CACHE" in
  let xdg = saved "XDG_CACHE_HOME" in
  let home = saved "HOME" in
  Fun.protect
    ~finally:(fun () ->
      restore "BOILERPLATE_SEARCH_CACHE" search_cache;
      restore "XDG_CACHE_HOME" xdg;
      restore "HOME" home)
    (fun () ->
      with_temp_dir (fun directory ->
          let xdg_dir = Filename.concat directory "xdg" in
          let home_dir = Filename.concat directory "home" in
          Unix.putenv "BOILERPLATE_SEARCH_CACHE" "";
          Unix.putenv "XDG_CACHE_HOME" xdg_dir;
          Unix.putenv "HOME" home_dir;
          assert (
            ok (Search_store.directory ())
            = Filename.concat xdg_dir "boilerplate/search");
          Unix.putenv "BOILERPLATE_SEARCH_CACHE"
            (Filename.concat directory "explicit");
          assert (
            ok (Search_store.directory ()) = Filename.concat directory "explicit");
          Unix.putenv "BOILERPLATE_SEARCH_CACHE" "";
          Unix.putenv "XDG_CACHE_HOME" "relative/cache";
          assert (
            ok (Search_store.directory ())
            = Filename.concat home_dir ".cache/boilerplate/search");
          Unix.putenv "XDG_CACHE_HOME" "";
          assert (
            ok (Search_store.directory ())
            = Filename.concat home_dir ".cache/boilerplate/search");
          Unix.putenv "HOME" "relative/home";
          assert (
            match Search_store.directory () with
            | Error _ -> true
            | Ok _ -> false);
          Unix.putenv "HOME" "";
          assert (
            match Search_store.directory () with
            | Error _ -> true
            | Ok _ -> false)))

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let test_hidden_unicode_retention () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let payload = "\xF3\xA0\x81\x8F" in
      let id =
        ok
          (Search_store.save_fetch ~url:"https://example.com"
             ~text:("before" ^ payload ^ "after"))
      in
      let cache_file =
        Filename.concat (Filename.concat directory "cache") (id ^ ".json")
      in
      let raw = read cache_file in
      let _, raw_report = Boilerplate.Hidden_unicode.clean raw in
      assert (raw_report.Boilerplate.Hidden_unicode.findings = []);
      let text, report = ok (Search_store.load_fetch_with_report ~id) in
      assert (text = "beforeafter");
      assert (report.Boilerplate.Hidden_unicode.findings = []);
      (* Simulate a retained entry written before the guard was added. *)
      let poisoned =
        Yojson.Basic.to_string
          (`Assoc
             [ "id", `String id; "kind", `String "fetch";
               "url", `String "https://example.com";
               "text", `String ("before" ^ payload ^ "after") ])
      in
      let channel = open_out_bin cache_file in
      Fun.protect
        ~finally:(fun () -> close_out channel)
        (fun () -> output_string channel poisoned);
      let text, report = ok (Search_store.load_fetch_with_report ~id) in
      assert (text = "beforeafter");
      assert (List.length report.Boilerplate.Hidden_unicode.findings = 1);
      assert
        ((List.hd report.Boilerplate.Hidden_unicode.findings).Boilerplate.Hidden_unicode.offset
         = 6))

let () =
  test_directory_defaults ();
  test_hidden_unicode_retention ();
  test_cache_round_trip_and_views ();
  test_fetch_retention_and_truncation ();
  test_load_validation ();
  test_slice_and_find_edges ();
  test_prune_keeps_search_entries_below_limit ();
  test_prune_keeps_newest_search_entries ();
  test_prune_skips_symlinks_and_malformed_entries ();
  print_endline "test_search_store: ok"
