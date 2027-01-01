module Session_index = Boilerplate.Session_index
module Recall = Boilerplate.Recall
module Tool = Boilerplate.Tool

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-session-index" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat path "cache");
  Unix.putenv "BOILERPLATE_RERANK_URL" "";
  Unix.putenv "BOILERPLATE_SESSION_INDEX_CANDIDATES" "";
  Unix.putenv "BOILERPLATE_SESSION_INDEX_RECENCY_WEIGHT_PERCENT" "";
  Unix.putenv "BOILERPLATE_SESSION_INDEX_HALF_LIFE_DAYS" "";
  Unix.putenv "BOILERPLATE_SESSION_INDEX_BUSY_TIMEOUT" "";
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let rec make_dirs path =
  if path = "" || path = "." || path = "/" then ()
  else (
    make_dirs (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let write path text =
  make_dirs (Filename.dirname path);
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

let count_occurrences text fragment =
  let length = String.length fragment in
  let rec loop index count =
    if index + length > String.length text then count
    else if String.sub text index length = fragment then
      loop (index + length) (count + 1)
    else loop (index + 1) count
  in
  loop 0 0

let index_of text fragment =
  let length = String.length fragment in
  let rec loop index =
    if index + length > String.length text then None
    else if String.sub text index length = fragment then Some index
    else loop (index + 1)
  in
  loop 0

let string value = `String value
let int value = `Int value

let header id =
  Yojson.Basic.to_string
    (`Assoc
       [ "type", `String "session";
         "version", `Int 3;
         "id", `String id;
         "timestamp", `String "2026-01-01T00:00:00Z" ])
  ^ "\n"

let message_line ?(parent = `Null) id role content timestamp =
  Yojson.Basic.to_string
    (`Assoc
       [ "type", `String "message";
         "id", `String id;
         "parentId", parent;
         "timestamp", `String timestamp;
         "message",
           `Assoc
             [ "role", `String role;
               "content", `String content;
               "timestamp", `Int 1 ] ])
  ^ "\n"

let entry_line id kind timestamp fields =
  Yojson.Basic.to_string
    (`Assoc
       ([ "type", `String kind;
          "id", `String id;
          "parentId", `Null;
          "timestamp", `String timestamp ]
       @ fields))
  ^ "\n"

let session_path directory id = Filename.concat directory (id ^ ".jsonl")

let write_session directory id lines =
  write (session_path directory id) (header id ^ String.concat "" lines)

let with_db path f =
  let db = Sqlite3.db_open ~mode:`READONLY path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () -> f db)

let with_rw_db path f =
  let db = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () -> f db)

let exec_sql db sql =
  match Sqlite3.exec db sql with
  | Sqlite3.Rc.OK | Sqlite3.Rc.DONE -> ()
  | rc -> failwith ("SQLite exec failed: " ^ Sqlite3.Rc.to_string rc)

let query_int path sql =
  with_db path (fun db ->
      let stmt = Sqlite3.prepare db sql in
      Fun.protect
        ~finally:(fun () -> ignore (Sqlite3.finalize stmt))
        (fun () ->
          match Sqlite3.step stmt with
          | Sqlite3.Rc.ROW -> Sqlite3.column_int64 stmt 0
          | _ -> 0L))

let query_text path sql =
  with_db path (fun db ->
      let stmt = Sqlite3.prepare db sql in
      Fun.protect
        ~finally:(fun () -> ignore (Sqlite3.finalize stmt))
        (fun () ->
          match Sqlite3.step stmt with
          | Sqlite3.Rc.ROW ->
            if Sqlite3.column_is_null stmt 0 then ""
            else Sqlite3.column_text stmt 0
          | _ -> ""))

let sql_string value =
  "'" ^ String.concat "''" (String.split_on_char '\'' value) ^ "'"

let search directory fields =
  ok (Session_index.search ~session_dir:directory (`Assoc fields))

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let test_pure_helpers () =
  assert
    (Session_index.fts_match_expr "or" [ "alpha"; "a\"b" ]
     = "\"alpha\" OR \"a\"\"b\"");
  assert
    (Session_index.fts_match_expr "and" [ "alpha"; "a\"b" ]
     = "\"alpha\" AND \"a\"\"b\"");
  assert
    (Session_index.fts_match_expr "phrase" [ "alpha"; "a\"b" ]
     = "\"alpha a\"\"b\"");
  List.iter
    (fun mode ->
      assert (Session_index.fts_match_expr mode [ "alpha" ] = "\"alpha\""))
    [ "or"; "and"; "phrase" ];
  List.iter
    (fun mode ->
      try
        ignore (Session_index.fts_match_expr mode [ "alpha" ]);
        failwith ("expected Invalid_argument for mode: " ^ mode)
      with Invalid_argument _ -> ())
    [ "xor" ];
  let format input =
    match Session_index.parse_utc_timestamp input with
    | Ok timestamp -> Session_index.format_utc_timestamp timestamp
    | Error error -> failwith error
  in
  assert (format "2026-12-30" = "2026-12-30T00:00:00.000000Z");
  assert (format "2026-12-30T13:00:00Z" = "2026-12-30T13:00:00.000000Z");
  assert
    (format "2026-12-30T14:00:00+01:00"
     = "2026-12-30T13:00:00.000000Z");
  assert
    (format "2026-12-30T13:00:00.123456Z"
     = "2026-12-30T13:00:00.123456Z");
  expect_error "invalid UTC timestamp"
    (Session_index.parse_utc_timestamp "2026-02-30");
  let now = 1_000_000.0 in
  let at_now =
    Session_index.recency_boost ~now ~weight:0.1 ~half_life_days:30.0
      ~ts:(Session_index.format_utc_timestamp now)
  in
  assert (abs_float (at_now -. 0.1) < 1e-9);
  let future =
    Session_index.recency_boost ~now ~weight:0.1 ~half_life_days:30.0
      ~ts:(Session_index.format_utc_timestamp (now +. 86400.0))
  in
  assert (abs_float (future -. 0.1) < 1e-9);
  let old =
    Session_index.recency_boost ~now ~weight:0.1 ~half_life_days:30.0
      ~ts:(Session_index.format_utc_timestamp (now -. (30.0 *. 86400.0)))
  in
  assert (abs_float (old -. 0.05) < 1e-9);
  assert (Session_index.normalize_bm25 [ -4.0; -2.0; 0.0 ] = [ 1.0; 0.5; 0.0 ]);
  assert (Session_index.normalize_bm25 [ 0.0 ] = [ 0.0 ]);
  assert (Session_index.normalize_scores [ 0.2; 0.9 ] = [ 0.2; 0.9 ]);
  assert (Session_index.normalize_scores [ -2.0; 2.0 ] = [ 0.0; 1.0 ]);
  assert (Session_index.normalize_scores [ 5.0; 5.0 ] = [ 0.0; 0.0 ]);
  let long = String.make 1200 'x' ^ "needle" ^ String.make 1200 'y' in
  let snippet =
    Session_index.snippet_for ~text:long ~terms:[ "needle" ]
      ~ts:"2026-01-01T00:00:00.000000Z" ~label:"session:demo entry=e offset=0"
  in
  assert (contains snippet "2026-01-01T00:00:00.000000Z");
  assert (contains snippet "needle");
  assert (String.length snippet <= 1024)

let test_index_all_entry_kinds_and_artifacts () =
  with_temp_dir (fun directory ->
      let timestamp = "2026-01-02T03:04:05Z" in
      let lines =
        [ message_line "m1" "user" "needle-message" timestamp;
          entry_line "c1" "compaction" timestamp
            [ "summary", `String "needle-compaction";
              "firstKeptEntryId", `String "m1" ];
          entry_line "b1" "branch_summary" timestamp
            [ "summary", `String "needle-branch" ];
          entry_line "cm1" "custom_message" timestamp
            [ "content", `String "needle-custom-message" ];
          entry_line "cu1" "custom" timestamp
            [ "customType", `String "boilerplate.rollback";
              "data", `Assoc [ "targetId", `String "needle-rollback" ] ];
          entry_line "ce1" "context_edit" timestamp
            [ "targetId", `String "needle-target";
              "replacement",
                `Assoc [ "content", `String "needle-context" ] ];
          entry_line "u1" "unknown" timestamp
            [ "payload", `String "needle-raw" ] ]
      in
      write_session directory "kinds" lines;
      write
        (Filename.concat directory "kinds.workspace/notes.txt")
        "needle-artifact-one\nneedle-artifact-two";
      let output =
        search directory
          [ "query", string "needle"; "limit", int 20 ]
      in
      assert (contains output.Tool.stdout "Total matches: 9");
      List.iter
        (fun fragment -> assert (contains output.Tool.stdout fragment))
        [ "needle-message";
          "needle-compaction";
          "needle-branch";
          "needle-custom-message";
          "needle-rollback";
          "needle-context";
          "needle-raw";
          "workspace:kinds/notes.txt:1";
          "workspace:kinds/notes.txt:2";
          "ts=2026-01-02T03:04:05.000000Z" ];
      let db = ok (Session_index.db_path ~session_dir:directory) in
      assert (query_int db "SELECT count(*) FROM documents" = 9L);
      assert (query_int db "SELECT count(*) FROM sources" = 2L);
      assert
        (query_int db "SELECT count(*) FROM documents WHERE source_type = 'entry'"
         = 7L);
      assert
        (query_int db
           "SELECT count(*) FROM documents WHERE source_type = 'artifact'"
         = 2L);
      let stemmed =
        ok
          (Session_index.search ~session_dir:directory
             (`Assoc [ "query", `String "running" ]))
      in
      assert (contains stemmed.Tool.stdout "Total matches: 0");
      write_session directory "stem"
        [ message_line "m1" "user" "the runner runs quickly" "2026-01-02T03:04:05Z" ];
      let stemmed =
        search directory [ "query", string "running" ]
      in
      assert (contains stemmed.Tool.stdout "session:stem entry=m1 offset=0");
      assert (contains output.Tool.stdout "kind=message role: user needle-message");
      let rebuilt = ok (Session_index.rebuild ~session_dir:directory) in
      assert (contains rebuilt "documents");
      let after_rebuild = search directory [ "query", string "needle"; "limit", int 20 ] in
      assert (contains after_rebuild.Tool.stdout "Total matches: 9");
      let rebuilt_again = ok (Session_index.rebuild ~session_dir:directory) in
      assert (contains rebuilt_again "documents");
      let after_rebuild_again =
        search directory [ "query", string "needle"; "limit", int 20 ]
      in
      assert (contains after_rebuild_again.Tool.stdout "Total matches: 9"))

let test_date_filters_and_validation () =
  with_temp_dir (fun directory ->
      write_session directory "dates"
        [ message_line "m1" "user" "date-needle one" "2026-01-01T00:00:00Z";
          message_line "m2" "user" "date-needle two" "2026-01-02T00:00:00Z";
          message_line "m3" "user" "date-needle three" "2026-01-03T00:00:00Z" ];
      let output =
        search directory
          [ "query", string "date-needle";
            "since", string "2026-01-02";
            "until", string "2026-01-03";
            "limit", int 20 ]
      in
      assert (contains output.Tool.stdout "Total matches: 1");
      assert (contains output.Tool.stdout "date-needle two");
      assert (not (contains output.Tool.stdout "date-needle one"));
      assert (not (contains output.Tool.stdout "date-needle three"));
      let inclusive =
        search directory
          [ "query", string "date-needle";
            "since", string "2026-01-03T00:00:00Z";
            "limit", int 20 ]
      in
      assert (contains inclusive.Tool.stdout "Total matches: 1");
      assert (contains inclusive.Tool.stdout "date-needle three");
      expect_error "invalid UTC timestamp"
        (Session_index.search ~session_dir:directory
           (`Assoc [ "query", `String "date-needle";
                     "since", `String "not-a-date" ]));
      expect_error "since must be before until"
        (Session_index.search ~session_dir:directory
           (`Assoc [ "query", `String "date-needle";
                     "since", `String "2026-01-03";
                     "until", `String "2026-01-02" ]));
      expect_error "since must be a string"
        (Session_index.search ~session_dir:directory
           (`Assoc [ "query", `String "date-needle"; "since", `Int 1 ])))

let test_search_modes () =
  with_temp_dir (fun directory ->
      let timestamp = "2026-01-01T00:00:00Z" in
      write_session directory "modes"
        [ message_line "both" "user" "alpha beta" timestamp;
          message_line "left" "user" "alpha gamma" timestamp;
          message_line "right" "user" "beta gamma" timestamp;
          message_line "separated" "user" "alpha gamma beta" timestamp ];
      let default_or = search directory [ "query", string "alpha beta" ] in
      let explicit_or =
        search directory
          [ "query", string "alpha beta"; "mode", string "or" ]
      in
      assert (default_or.Tool.stdout = explicit_or.Tool.stdout);
      assert (contains default_or.Tool.stdout "Total matches: 4");
      let and_output =
        search directory
          [ "query", string "alpha beta"; "mode", string "and" ]
      in
      assert (contains and_output.Tool.stdout "Total matches: 2");
      assert (contains and_output.Tool.stdout "entry=both");
      assert (contains and_output.Tool.stdout "entry=separated");
      assert (not (contains and_output.Tool.stdout "entry=left"));
      assert (not (contains and_output.Tool.stdout "entry=right"));
      let phrase_output =
        search directory
          [ "query", string "alpha beta"; "mode", string "phrase" ]
      in
      assert (contains phrase_output.Tool.stdout "Total matches: 1");
      assert (contains phrase_output.Tool.stdout "entry=both");
      assert (not (contains phrase_output.Tool.stdout "entry=separated"));
      let single_default = search directory [ "query", string "alpha" ] in
      assert (contains single_default.Tool.stdout "Total matches: 3");
      List.iter
        (fun mode ->
          let output =
            search directory
              [ "query", string "alpha"; "mode", string mode ]
          in
          assert (output.Tool.stdout = single_default.Tool.stdout))
        [ "or"; "and"; "phrase" ])

let test_search_rejects_invalid_mode () =
  with_temp_dir (fun directory ->
      List.iter
        (fun mode ->
          expect_error "invalid mode"
            (Session_index.search ~session_dir:directory
               (`Assoc [ "query", `String "alpha"; "mode", `String mode ])))
        [ "xor" ];
      expect_error "mode must be a string"
        (Session_index.search ~session_dir:directory
           (`Assoc [ "query", `String "alpha"; "mode", `Int 1 ])))

let test_incremental_append_and_partial_line () =
  with_temp_dir (fun directory ->
      let path = session_path directory "append" in
      let first = message_line "m1" "user" "append-old-needle" "2026-01-01T00:00:00Z" in
      write_session directory "append" [ first ];
      let initial = search directory [ "query", string "append-old-needle" ] in
      assert (contains initial.Tool.stdout "Total matches: 1");
      let db = ok (Session_index.db_path ~session_dir:directory) in
      let first_offset =
        query_int db
          (Printf.sprintf "SELECT offset_bytes FROM sources WHERE path = %s"
             (sql_string path))
      in
      assert (first_offset = Int64.of_int (String.length (header "append" ^ first)));
      let partial =
        message_line "m2" "user" "append-partial-needle" "2026-01-01T00:00:01Z"
      in
      let partial_without_newline =
        String.sub partial 0 (String.length partial - 1)
      in
      let channel = open_out_gen [ Open_append; Open_binary ] 0o600 path in
      output_string channel partial_without_newline;
      close_out channel;
      let during =
        search directory [ "query", string "append-partial-needle" ]
      in
      assert (contains during.Tool.stdout "Total matches: 0");
      let partial_offset =
        query_int db
          (Printf.sprintf "SELECT offset_bytes FROM sources WHERE path = %s"
             (sql_string path))
      in
      assert (partial_offset = first_offset);
      let channel = open_out_gen [ Open_append; Open_binary ] 0o600 path in
      output_char channel '\n';
      close_out channel;
      let after =
        search directory
          [ "query", string "append-partial-needle"; "limit", int 20 ]
      in
      assert (contains after.Tool.stdout "Total matches: 1");
      assert (contains after.Tool.stdout "session:append entry=m2 offset=1");
      let final_offset =
        query_int db
          (Printf.sprintf "SELECT offset_bytes FROM sources WHERE path = %s"
             (sql_string path))
      in
      assert (final_offset = Int64.of_int (String.length (read path))))

let test_session_rewrite_and_truncation () =
  with_temp_dir (fun directory ->
      let path = session_path directory "rewrite" in
      write_session directory "rewrite"
        [ message_line "m1" "user" "rewrite-old-needle" "2026-01-01T00:00:00Z" ];
      let old = search directory [ "query", string "rewrite-old-needle" ] in
      assert (contains old.Tool.stdout "Total matches: 1");
      let replacement = Filename.concat directory "replacement.jsonl" in
      write replacement
        (header "rewrite"
         ^ message_line "m1" "user" "rewrite-new-needle" "2026-01-01T00:00:00Z");
      Unix.rename replacement path;
      let old_after =
        search directory [ "query", string "rewrite-old-needle" ]
      in
      assert (contains old_after.Tool.stdout "Total matches: 0");
      let new_after =
        search directory [ "query", string "rewrite-new-needle" ]
      in
      assert (contains new_after.Tool.stdout "Total matches: 1");
      let channel = open_out_bin path in
      output_string channel
        (header "rewrite"
         ^ message_line "m1" "user" "rewrite-x-needle" "2026-01-01T00:00:00Z");
      close_out channel;
      let new_after_old =
        search directory [ "query", string "rewrite-new-needle" ]
      in
      assert (contains new_after_old.Tool.stdout "Total matches: 0");
      let short =
        search directory [ "query", string "rewrite-x-needle" ]
      in
      assert (contains short.Tool.stdout "Total matches: 1"))

let test_bm25_relevance_ordering () =
  with_temp_dir (fun directory ->
      let filler = String.concat " " (List.init 120 (fun _ -> "filler")) in
      write_session directory "low"
        [ message_line "m1" "user" ("bm25-needle " ^ filler) "2026-01-01T00:00:00Z" ];
      write_session directory "high"
        [ message_line "m1" "user" "bm25-needle bm25-needle bm25-needle"
            "2026-01-01T00:00:00Z" ];
      let output = search directory [ "query", string "bm25-needle" ] in
      assert (contains output.Tool.stdout "Total matches: 2");
      let low_position = index_of output.Tool.stdout "session:low entry=m1" in
      let high_position = index_of output.Tool.stdout "session:high entry=m1" in
      assert (Option.get high_position < Option.get low_position))

let test_artifact_trailing_newline () =
  with_temp_dir (fun directory ->
      write_session directory "trailing"
        [ message_line "m1" "user" "safe" "2026-01-01T00:00:00Z" ];
      write
        (Filename.concat directory "trailing.workspace/note.txt")
        "trailing-needle\n";
      let output = search directory [ "query", string "trailing-needle" ] in
      assert (contains output.Tool.stdout "Total matches: 1");
      let db = ok (Session_index.db_path ~session_dir:directory) in
      assert
        (query_int db
           "SELECT count(*) FROM documents WHERE workspace_id = 'trailing'"
         = 1L))

let test_artifact_change_and_deletion_reconciliation () =
  with_temp_dir (fun directory ->
      write_session directory "artifact"
        [ message_line "m1" "user" "artifact-safe" "2026-01-01T00:00:00Z" ];
      let artifact =
        Filename.concat directory "artifact.workspace/note.txt"
      in
      write artifact "artifact-old-needle";
      let old = search directory [ "query", string "artifact-old-needle" ] in
      assert (contains old.Tool.stdout "workspace:artifact/note.txt:1");
      write artifact "artifact-new-needle";
      let old_after = search directory [ "query", string "artifact-old-needle" ] in
      assert (contains old_after.Tool.stdout "Total matches: 0");
      let new_after = search directory [ "query", string "artifact-new-needle" ] in
      assert (contains new_after.Tool.stdout "workspace:artifact/note.txt:1");
      Sys.remove artifact;
      Sys.remove (session_path directory "artifact");
      let removed = search directory [ "query", string "artifact-new-needle" ] in
      assert (contains removed.Tool.stdout "Total matches: 0");
      let db = ok (Session_index.db_path ~session_dir:directory) in
      assert (query_int db "SELECT count(*) FROM documents" = 0L);
      assert (query_int db "SELECT count(*) FROM sources" = 0L))

let test_empty_message_content_is_skipped () =
  with_temp_dir (fun directory ->
      let timestamp = "2026-01-01T00:00:00Z" in
      write_session directory "empty-content"
        [ entry_line "missing" "message" timestamp
            [ "message", `Assoc [ "role", `String "user" ] ];
          entry_line "empty" "message" timestamp
            [ "message",
              `Assoc [ "role", `String "user"; "content", `List [] ] ];
          message_line "empty-string" "user" "" timestamp;
          message_line "valid" "user" "indexable-needle" timestamp ];
      write_session directory "malformed-content"
        [ entry_line "malformed" "message" timestamp
            [ "message",
              `Assoc
                [ "role", `String "user";
                  "content",
                  `List [ `Assoc [ "type", `String "text" ] ] ] ] ];
      let output = search directory [ "query", string "indexable-needle" ] in
      assert (contains output.Tool.stdout "Total matches: 1");
      assert (not (contains output.Tool.stderr "message has no content"));
      let expected =
        Printf.sprintf
          "session malformed-content entry 0 at byte %d: text content block has no text"
          (String.length (header "malformed-content"))
      in
      assert (contains output.Tool.stderr expected);
      let db = ok (Session_index.db_path ~session_dir:directory) in
      assert
        (query_int db
           "SELECT count(*) FROM documents WHERE session_id = 'empty-content'"
         = 1L);
      assert
        (query_int db
           (Printf.sprintf
              "SELECT count(*) FROM sources WHERE path = %s AND error IS NOT NULL"
              (sql_string (session_path directory "empty-content")))
         = 0L);
      assert
        (query_int db
           (Printf.sprintf
              "SELECT count(*) FROM sources WHERE path = %s AND error IS NOT NULL"
              (sql_string (session_path directory "malformed-content")))
         = 1L))

let test_entry_diagnostic_uses_entry_and_byte_units () =
  with_temp_dir (fun directory ->
      let timestamp = "2026-01-01T00:00:00Z" in
      let first = message_line "first" "user" "first entry" timestamp in
      let malformed =
        entry_line "malformed" "message" timestamp
          [ "message",
            `Assoc
              [ "role", `String "user";
                "content",
                `List [ `Assoc [ "type", `String "text" ] ] ] ]
      in
      write_session directory "units" [ first; malformed ];
      let output = search directory [ "query", string "no-match" ] in
      let byte_offset = String.length (header "units" ^ first) in
      let expected =
        Printf.sprintf "session units entry 1 at byte %d:" byte_offset
      in
      assert (contains output.Tool.stderr expected);
      assert (not (contains output.Tool.stderr "session units raw offset 1:")))

let test_old_schema_cache_is_rebuilt () =
  with_temp_dir (fun directory ->
      let timestamp = "2026-01-01T00:00:00Z" in
      let path = session_path directory "old-schema" in
      write_session directory "old-schema"
        [ entry_line "empty" "message" timestamp
            [ "message", `Assoc [ "role", `String "user" ] ];
          message_line "valid" "user" "schema-needle" timestamp ];
      let initial = search directory [ "query", string "schema-needle" ] in
      assert (contains initial.Tool.stdout "Total matches: 1");
      let db_path = ok (Session_index.db_path ~session_dir:directory) in
      with_rw_db db_path (fun db ->
          exec_sql db
            "UPDATE meta SET value = '2' WHERE key = 'schema_version'";
          exec_sql db
            (Printf.sprintf
               "UPDATE sources SET error = 'stale empty-content error' WHERE path = %s"
               (sql_string path));
          exec_sql db
            "INSERT INTO documents (doc_id, source_type, session_id, entry_index, entry_id, kind, role, workspace_id, relative_path, line_number, ts, text) VALUES ('s:old-schema:0', 'entry', 'old-schema', 0, 'empty', 'message', 'user', NULL, NULL, NULL, '2026-01-01T00:00:00.000000Z', '')");
      let refreshed = search directory [ "query", string "schema-needle" ] in
      assert (contains refreshed.Tool.stdout "Total matches: 1");
      assert
        (query_int db_path
           "SELECT count(*) FROM documents WHERE doc_id = 's:old-schema:0'"
         = 0L);
      assert
        (query_int db_path
           (Printf.sprintf
              "SELECT count(*) FROM sources WHERE path = %s AND error IS NOT NULL"
              (sql_string path))
         = 0L);
      assert
        (query_text db_path
           "SELECT value FROM meta WHERE key = 'schema_version'"
         = "4");
      assert
        (query_int db_path
           "SELECT count(*) FROM documents WHERE session_id = 'old-schema'"
         = 1L))

let test_invalid_utf8_session_and_artifact () =
  with_temp_dir (fun directory ->
      let invalid_session =
        "{\"type\":\"message\",\"id\":\"bad\",\"parentId\":null,"
        ^ "\"timestamp\":\"2026-01-01T00:00:01Z\","
        ^ "\"message\":{\"role\":\"user\",\"content\":\"bad\xffneedle\"}}\n"
      in
      write_session directory "utf8"
        [ message_line "m1" "user" "valid-before-needle" "2026-01-01T00:00:00Z";
          invalid_session;
          message_line "m2" "user" "valid-after-needle" "2026-01-01T00:00:02Z" ];
      let before = search directory [ "query", string "valid-before-needle" ] in
      assert (contains before.Tool.stdout "Total matches: 1");
      let after = search directory [ "query", string "valid-after-needle" ] in
      assert (contains after.Tool.stdout "Total matches: 1");
      let db = ok (Session_index.db_path ~session_dir:directory) in
      let error =
        query_text db
          (Printf.sprintf "SELECT error FROM sources WHERE path = %s"
             (sql_string (session_path directory "utf8")))
      in
      assert (contains error "session utf8 entry 1 at byte ");
      write
        (Filename.concat directory "utf8.workspace/note.txt")
        "artifact-good-needle\nartifact-bad\xffneedle\n";
      let good = search directory [ "query", string "artifact-good-needle" ] in
      assert (contains good.Tool.stdout "Total matches: 1");
      let bad = search directory [ "query", string "artifact-badneedle" ] in
      assert (contains bad.Tool.stdout "Total matches: 0");
      assert
        (contains good.Tool.stderr "invalid UTF-8"
        || contains bad.Tool.stderr "invalid UTF-8"))

let can_read path =
  try
    let channel = open_in_bin path in
    close_in channel;
    true
  with Sys_error _ -> false

let test_transient_read_error_retries () =
  with_temp_dir (fun directory ->
      let session = session_path directory "retry-session" in
      write_session directory "retry-session"
        [ message_line "m1" "user" "session-retry-needle" "2026-01-01T00:00:00Z" ];
      Unix.chmod session 0o000;
      let session_readable = can_read session in
      let session_failed =
        search directory [ "query", string "session-retry-needle" ]
      in
      if not session_readable then (
        assert (contains session_failed.Tool.stdout "Total matches: 0");
        assert (contains session_failed.Tool.stderr "Permission denied"));
      Unix.chmod session 0o600;
      let session_retried =
        search directory [ "query", string "session-retry-needle" ]
      in
      assert (contains session_retried.Tool.stdout "Total matches: 1");
      assert (contains session_retried.Tool.stdout "session:retry-session entry=m1");
      write_session directory "retry"
        [ message_line "m1" "user" "safe" "2026-01-01T00:00:00Z" ];
      let artifact = Filename.concat directory "retry.workspace/note.txt" in
      write artifact "artifact-retry-needle";
      Unix.chmod artifact 0o000;
      let readable = can_read artifact in
      let failed = search directory [ "query", string "artifact-retry-needle" ] in
      if not readable then (
        assert (contains failed.Tool.stdout "Total matches: 0");
        assert (contains failed.Tool.stderr "Permission denied"));
      Unix.chmod artifact 0o600;
      let retried =
        search directory [ "query", string "artifact-retry-needle" ]
      in
      assert (contains retried.Tool.stdout "Total matches: 1");
      assert (contains retried.Tool.stdout "workspace:retry/note.txt:1"))

let test_artifact_size_bound () =
  with_temp_dir (fun directory ->
      write_session directory "large"
        [ message_line "m1" "user" "safe" "2026-01-01T00:00:00Z" ];
      write
        (Filename.concat directory "large.workspace/oversize.txt")
        ("oversize-needle" ^ String.make (1024 * 1024) 'x');
      let output = search directory [ "query", string "oversize-needle" ] in
      assert (contains output.Tool.stdout "Total matches: 0");
      assert (contains output.Tool.stderr "skipped by search size bound");
      assert output.Tool.truncated)

let test_artifact_aggregate_bound () =
  with_temp_dir (fun directory ->
      write_session directory "aggregate"
        [ message_line "m1" "user" "safe" "2026-01-01T00:00:00Z" ];
      let marker = "aggregate " in
      let padding = String.make (1024 * 1024 - String.length marker) 'x' in
      for index = 0 to 16 do
        write
          (Filename.concat directory
             (Printf.sprintf "aggregate.workspace/file-%02d.txt" index))
          (marker ^ padding)
      done;
      let output = search directory [ "query", string "aggregate" ] in
      assert (contains output.Tool.stdout "Total matches: 16");
      assert (contains output.Tool.stderr "skipped by search size bound");
      assert (contains output.Tool.stderr "search bounds reached");
      assert output.Tool.truncated;
      let db = ok (Session_index.db_path ~session_dir:directory) in
      assert
        (query_int db
           "SELECT count(*) FROM documents WHERE relative_path = 'file-16.txt'"
         = 0L);
      assert
        (query_int db
           "SELECT count(*) FROM documents WHERE relative_path = 'file-00.txt'"
         = 1L))

let fake_curl directory =
  let path = Filename.concat directory "fake-curl" in
  write path
    {|#!/bin/sh
out=
request=
while [ $# -gt 0 ]; do
  case "$1" in
    --output) out=$2; shift 2 ;;
    --data-binary) request=${2#@}; shift 2 ;;
    *) shift ;;
  esac
done
cp "$request" "$RERANK_TEST_REQUEST"
case "${RERANK_TEST_MODE:-normal}" in
  fail) exit 22 ;;
  *) cp "$RERANK_TEST_RESPONSE" "$out" ;;
esac
|};
  Unix.chmod path 0o755;
  path

let configure_rerank directory response =
  let response_path = Filename.concat directory "rerank-response.json" in
  write response_path response;
  let request_path = Filename.concat directory "rerank-request.json" in
  let curl = fake_curl directory in
  Unix.putenv "CURL" curl;
  Unix.putenv "RERANK_TEST_RESPONSE" response_path;
  Unix.putenv "RERANK_TEST_REQUEST" request_path;
  Unix.putenv "RERANK_TEST_MODE" "normal";
  Unix.putenv "BOILERPLATE_RERANK_URL" "http://127.0.0.1:9/rerank";
  Unix.putenv "BOILERPLATE_RERANK_MODEL" "test-model";
  Unix.putenv "BOILERPLATE_RERANK_API_KEY" "";
  Unix.putenv "BOILERPLATE_RERANK_FORMAT" "cohere";
  Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "5"

let test_incremental_append_after_failed_tail () =
  with_temp_dir (fun directory ->
      write_session directory "failed-tail"
        [ message_line "m1" "user" "tail-good-needle" "2026-01-01T00:00:00Z";
          entry_line "bad" "message" "2026-01-01T00:00:01Z"
            [ "message", `Assoc [ "role", `String "user" ] ] ];
      let first = search directory [ "query", string "tail-good-needle" ] in
      assert (contains first.Tool.stdout "Total matches: 1");
      let path = session_path directory "failed-tail" in
      let channel = open_out_gen [ Open_append; Open_binary ] 0o600 path in
      output_string channel
        (message_line "m2" "user" "tail-after-needle" "2026-01-01T00:00:02Z");
      close_out channel;
      let after = search directory [ "query", string "tail-after-needle" ] in
      assert (contains after.Tool.stdout "Total matches: 1");
      assert (contains after.Tool.stdout "session:failed-tail entry=m2 offset=2");
      let db = ok (Session_index.db_path ~session_dir:directory) in
      assert
        (query_int db
           (Printf.sprintf
              "SELECT entry_count FROM sources WHERE path = %s"
              (sql_string path))
         = 3L);
      let read_back =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (`Assoc
                [ "id", `String "failed-tail"; "offset", `Int 2; "limit", `Int 1 ]))
      in
      assert (contains read_back.Tool.stdout "raw offset=2");
      assert (contains read_back.Tool.stdout "tail-after-needle"))

let test_equal_size_in_place_rewrite () =
  with_temp_dir (fun directory ->
      let path = session_path directory "equal" in
      write_session directory "equal"
        [ message_line "m1" "user" "equal-old-needle" "2026-01-01T00:00:00Z" ];
      Unix.utimes path 10. 10.;
      let old = search directory [ "query", string "equal-old-needle" ] in
      assert (contains old.Tool.stdout "Total matches: 1");
      let channel = open_out_bin path in
      output_string channel
        (header "equal"
         ^ message_line "m1" "user" "equal-new-needle" "2026-01-01T00:00:00Z");
      close_out channel;
      Unix.utimes path 20. 20.;
      let old_after = search directory [ "query", string "equal-old-needle" ] in
      assert (contains old_after.Tool.stdout "Total matches: 0");
      let new_after = search directory [ "query", string "equal-new-needle" ] in
      assert (contains new_after.Tool.stdout "Total matches: 1"))

let test_header_missing_retries_after_append () =
  with_temp_dir (fun directory ->
      let empty_path = Filename.concat directory "empty.jsonl" in
      write empty_path "";
      let empty = search directory [ "query", string "empty-needle" ] in
      assert (contains empty.Tool.stdout "Total matches: 0");
      assert (contains empty.Tool.stderr "session has no header");
      let channel = open_out_gen [ Open_append; Open_binary ] 0o600 empty_path in
      output_string channel
        (header "empty"
         ^ message_line "m1" "user" "empty-needle" "2026-01-01T00:00:00Z");
      close_out channel;
      let empty_after = search directory [ "query", string "empty-needle" ] in
      assert (contains empty_after.Tool.stdout "Total matches: 1");
      assert (contains empty_after.Tool.stdout "session:empty entry=m1 offset=0");
      assert (not (contains empty_after.Tool.stderr "session has no header"));
      let partial_path = Filename.concat directory "partial.jsonl" in
      let full_header = header "partial" in
      write partial_path (String.sub full_header 0 (String.length full_header - 1));
      let partial = search directory [ "query", string "partial-needle" ] in
      assert (contains partial.Tool.stdout "Total matches: 0");
      assert (contains partial.Tool.stderr "session has no header");
      let channel = open_out_gen [ Open_append; Open_binary ] 0o600 partial_path in
      output_string channel
        ("\n"
         ^ message_line "m1" "user" "partial-needle" "2026-01-01T00:00:00Z");
      close_out channel;
      let partial_after =
        search directory [ "query", string "partial-needle" ]
      in
      assert (contains partial_after.Tool.stdout "Total matches: 1");
      assert (contains partial_after.Tool.stdout "session:partial entry=m1 offset=0");
      assert (not (contains partial_after.Tool.stderr "session has no header")))

let test_invalid_header_append_is_skipped () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "bad-header.jsonl" in
      write path "not json\n";
      let initial = search directory [ "query", string "header-needle" ] in
      assert (contains initial.Tool.stdout "Total matches: 0");
      assert (contains initial.Tool.stderr "first JSONL record must be a session header");
      let channel = open_out_gen [ Open_append; Open_binary ] 0o600 path in
      output_string channel
        (message_line "m1" "user" "header-needle" "2026-01-01T00:00:00Z");
      close_out channel;
      let appended = search directory [ "query", string "header-needle" ] in
      assert (contains appended.Tool.stdout "Total matches: 0");
      let replacement = Filename.concat directory "replacement.jsonl" in
      write replacement
        (header "bad-header"
         ^ message_line "m1" "user" "header-needle" "2026-01-01T00:00:00Z");
      Unix.rename replacement path;
      let repaired = search directory [ "query", string "header-needle" ] in
      assert (contains repaired.Tool.stdout "Total matches: 1"))

let with_writer_lock db_path f =
  let ready_read, ready_write = Unix.pipe () in
  let release_read, release_write = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
    Unix.close ready_read;
    Unix.close release_write;
    (try
       let db = Sqlite3.db_open db_path in
       Sqlite3.busy_timeout db 5000;
       (match Sqlite3.exec db "BEGIN IMMEDIATE" with
        | Sqlite3.Rc.OK -> ()
        | _ -> Unix._exit 2);
       ignore (Unix.write ready_write (Bytes.of_string "r") 0 1);
       ignore (Unix.read release_read (Bytes.create 1) 0 1);
       ignore (Sqlite3.exec db "ROLLBACK");
       ignore (Sqlite3.db_close db);
       Unix.close ready_write;
       Unix.close release_read;
       Unix._exit 0
     with _ -> Unix._exit 1)
  | pid ->
    Unix.close ready_write;
    Unix.close release_read;
    ignore (Unix.read ready_read (Bytes.create 1) 0 1);
    let release () =
      ignore (Unix.write release_write (Bytes.of_string "x") 0 1);
      Unix.close release_write;
      Unix.close ready_read;
      let _, status = Unix.waitpid [] pid in
      match status with
      | Unix.WEXITED 0 -> ()
      | _ -> failwith "writer lock child failed"
    in
    Fun.protect ~finally:release (fun () -> f ())

let test_reranker_ordering_and_fallback () =
  with_temp_dir (fun directory ->
      write_session directory "a"
        [ message_line "m1" "user" "rerank-needle" "2026-01-01T00:00:00Z" ];
      write_session directory "b"
        [ message_line "m1" "user" "rerank-needle" "2026-01-01T00:00:00Z" ];
      configure_rerank directory
        "{\"results\":[{\"index\":0,\"relevance_score\":0.1},{\"index\":1,\"relevance_score\":0.9}]}";
      let ranked = search directory [ "query", string "rerank-needle" ] in
      assert (contains ranked.Tool.stdout "Total matches: 2");
      let request =
        read (Filename.concat directory "rerank-request.json")
      in
      (match Yojson.Basic.from_string request with
       | `Assoc fields -> (
         match List.assoc_opt "documents" fields with
         | Some (`List documents) -> assert (List.length documents = 2)
         | _ -> failwith "rerank request has no documents array")
       | _ -> failwith "rerank request is not an object");
      let a_position = index_of ranked.Tool.stdout "session:a entry=m1" in
      let b_position = index_of ranked.Tool.stdout "session:b entry=m1" in
      assert (b_position <> None && a_position <> None);
      assert (Option.get b_position < Option.get a_position);
      configure_rerank directory
        "{\"results\":[{\"index\":0,\"relevance_score\":-1.0},{\"index\":1,\"relevance_score\":2.0}]}";
      let normalized = search directory [ "query", string "rerank-needle" ] in
      assert
        (Option.get (index_of normalized.Tool.stdout "session:b entry=m1")
        < Option.get (index_of normalized.Tool.stdout "session:a entry=m1"));
      Unix.putenv "RERANK_TEST_MODE" "fail";
      let failed = search directory [ "query", string "rerank-needle" ] in
      assert (contains failed.Tool.stderr
                "reranker unavailable; results ordered by BM25 + recency");
      assert (Option.get (index_of failed.Tool.stdout "session:a entry=m1")
              < Option.get (index_of failed.Tool.stdout "session:b entry=m1"));
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      let disabled = search directory [ "query", string "rerank-needle" ] in
      assert (disabled.Tool.stderr = "");
      assert (Option.get (index_of disabled.Tool.stdout "session:a entry=m1")
              < Option.get (index_of disabled.Tool.stdout "session:b entry=m1")))

let test_busy_refresh_warning () =
  with_temp_dir (fun directory ->
      let path = session_path directory "busy" in
      write_session directory "busy"
        [ message_line "m1" "user" "busy-old-needle" "2026-01-01T00:00:00Z" ];
      let _ = search directory [ "query", string "busy-old-needle" ] in
      let db_path = ok (Session_index.db_path ~session_dir:directory) in
      with_writer_lock db_path (fun () ->
          let channel = open_out_gen [ Open_append; Open_binary ] 0o600 path in
          output_string channel
            (message_line "m2" "user" "busy-new-needle" "2026-01-01T00:00:01Z");
          close_out channel;
          Unix.putenv "BOILERPLATE_SESSION_INDEX_BUSY_TIMEOUT" "1";
          let busy = search directory [ "query", string "busy-new-needle" ] in
          assert (contains busy.Tool.stderr
                    "index refresh busy; showing current index");
          assert busy.Tool.truncated);
      Unix.putenv "BOILERPLATE_SESSION_INDEX_BUSY_TIMEOUT" "";
      let after = search directory [ "query", string "busy-new-needle" ] in
      assert (contains after.Tool.stdout "Total matches: 1"))

let test_concurrent_reader_during_writer () =
  with_temp_dir (fun directory ->
      write_session directory "reader"
        [ message_line "m1" "user" "reader-needle" "2026-01-01T00:00:00Z" ];
      let _ = search directory [ "query", string "reader-needle" ] in
      let db_path = ok (Session_index.db_path ~session_dir:directory) in
      with_writer_lock db_path (fun () ->
          let output = search directory [ "query", string "reader-needle" ] in
          assert (contains output.Tool.stdout "Total matches: 1");
          assert (not (contains output.Tool.stderr "index refresh busy"));
          assert (not output.Tool.truncated)))

let test_recency_ordering_and_weight_override () =
  with_temp_dir (fun directory ->
      write_session directory "a"
        [ message_line "m1" "user" "recency-needle" "2026-01-01T00:00:00Z" ];
      write_session directory "z"
        [ message_line "m1" "user" "recency-needle" "2026-12-30T00:00:00Z" ];
      let weighted = search directory [ "query", string "recency-needle" ] in
      let a_position = index_of weighted.Tool.stdout "session:a entry=m1" in
      let z_position = index_of weighted.Tool.stdout "session:z entry=m1" in
      assert (Option.get z_position < Option.get a_position);
      Unix.putenv "BOILERPLATE_SESSION_INDEX_RECENCY_WEIGHT_PERCENT" "0";
      let unweighted = search directory [ "query", string "recency-needle" ] in
      assert
        (Option.get (index_of unweighted.Tool.stdout "session:a entry=m1")
        < Option.get (index_of unweighted.Tool.stdout "session:z entry=m1")))

let test_initial_creation_race () =
  with_temp_dir (fun directory ->
      write_session directory "race"
        [ message_line "m1" "user" "race-needle" "2026-01-01T00:00:00Z" ];
      let children = ref [] in
      for _ = 1 to 4 do
        match Unix.fork () with
        | 0 -> (
          match
            Session_index.search ~session_dir:directory
              (`Assoc [ "query", `String "race-needle" ])
          with
          | Ok _ -> Unix._exit 0
          | Error _ -> Unix._exit 1)
        | pid -> children := pid :: !children
      done;
      List.iter
        (fun pid ->
          let _, status = Unix.waitpid [] pid in
          match status with
          | Unix.WEXITED 0 -> ()
          | _ -> failwith "concurrent initial index creation failed")
        !children;
      let output = search directory [ "query", string "race-needle" ] in
      assert (contains output.Tool.stdout "Total matches: 1"))

let test_candidate_cap_paging () =
  with_temp_dir (fun directory ->
      let lines =
        List.init 60 (fun index ->
            message_line (Printf.sprintf "m%d" index) "user"
              (Printf.sprintf "cap-needle %d" index)
              "2026-01-01T00:00:00Z")
      in
      write_session directory "cap" lines;
      let first = search directory [ "query", string "cap-needle"; "limit", int 10 ] in
      assert (contains first.Tool.stdout "Total matches: 60");
      assert (contains first.Tool.stderr "candidate cap");
      assert first.Tool.truncated;
      let sixth =
        search directory
          [ "query", string "cap-needle"; "limit", int 10; "page", int 6 ]
      in
      assert (contains sixth.Tool.stdout "Total matches: 60");
      assert (contains sixth.Tool.stdout "candidate cap was reached");
      assert (contains sixth.Tool.stdout "retained available pages: 1..5"))

let test_index_lives_in_session_directory () =
  with_temp_dir (fun directory ->
      let first = Filename.concat directory "first" in
      let second = Filename.concat directory "second" in
      make_dirs first;
      make_dirs second;
      write_session first "alpha"
        [ message_line "m1" "user" "alpha-needle" "2026-01-01T00:00:00Z" ];
      write_session second "beta"
        [ message_line "m1" "user" "beta-needle" "2026-01-01T00:00:00Z" ];
      let first_output = search first [ "query", string "alpha-needle" ] in
      assert (contains first_output.Tool.stdout "Total matches: 1");
      let first_db = Filename.concat first ".session-index/index.sqlite3" in
      assert (Sys.file_exists first_db);
      assert (
        not
          (Sys.file_exists
             (Filename.concat directory "cache/session-index/index.sqlite3")));
      ignore (search second [ "query", string "beta-needle" ]);
      let second_db = Filename.concat second ".session-index/index.sqlite3" in
      assert (Sys.file_exists second_db);
      assert (query_int first_db "SELECT count(*) FROM documents" = 1L);
      assert (query_int second_db "SELECT count(*) FROM documents" = 1L);
      let again = search first [ "query", string "alpha-needle" ] in
      assert (contains again.Tool.stdout "Total matches: 1");
      assert (query_int first_db "SELECT count(*) FROM documents" = 1L);
      let files, _ = ok (Boilerplate.Session_source.session_files first) in
      assert (List.length files = 1);
      let workspaces, _ =
        ok (Boilerplate.Session_source.workspace_directories first)
      in
      assert (workspaces = []))

let test_session_id_filter () =
  with_temp_dir (fun directory ->
      write_session directory "alpha"
        [ message_line "a1" "user" "shared-needle alpha-one" "2026-01-01T00:00:00Z";
          message_line "a2" "user" "shared-needle alpha-two" "2026-01-02T00:00:00Z";
          message_line "d1" "user" "dated-needle alpha-one" "2026-01-01T00:00:00Z";
          message_line "d2" "user" "dated-needle alpha-two" "2026-01-02T00:00:00Z" ];
      write_session directory "beta"
        [ message_line "b1" "user" "shared-needle beta" "2026-01-02T00:00:00Z";
          message_line "d3" "user" "dated-needle beta" "2026-01-02T00:00:00Z" ];
      write_session directory "gamma"
        [ message_line "g1" "user" "shared-needle gamma"
            "2026-01-02T00:00:00Z" ];
      write_session directory "empty" [];
      write (Filename.concat directory "alpha.workspace/notes.txt")
        "shared-needle artifact";
      let all = search directory [ "query", string "shared-needle"; "limit", int 20 ] in
      assert (contains all.Tool.stdout "Total matches: 5");
      let one =
        search directory
          [ "query", string "shared-needle"; "session_id", string "alpha";
            "limit", int 20 ]
      in
      assert (contains one.Tool.stdout "Total matches: 3");
      assert (contains one.Tool.stdout "session:alpha");
      assert (contains one.Tool.stdout "workspace:alpha/notes.txt");
      assert (not (contains one.Tool.stdout "session:beta"));
      assert (not (contains one.Tool.stdout "session:gamma"));
      let several =
        search directory
          [ "query", string "shared-needle";
            "session_id", `List [ string "alpha"; string "beta" ];
            "limit", int 20 ]
      in
      assert (contains several.Tool.stdout "Total matches: 4");
      assert (contains several.Tool.stdout "session:alpha");
      assert (contains several.Tool.stdout "session:beta");
      assert (not (contains several.Tool.stdout "session:gamma"));
      let second_page =
        search directory
          [ "query", string "shared-needle"; "session_id", string "alpha";
            "limit", int 1; "page", int 2 ]
      in
      assert (contains second_page.Tool.stdout "Total matches: 3");
      assert (contains second_page.Tool.stdout "Page 2");
      assert (contains second_page.Tool.stdout "session:alpha"
              || contains second_page.Tool.stdout "workspace:alpha/");
      assert (not (contains second_page.Tool.stdout "session:beta"));
      assert (not (contains second_page.Tool.stdout "session:gamma"));
      let bounded =
        search directory
          [ "query", string "dated-needle"; "session_id", string "alpha";
            "since", string "2026-01-02"; "until", string "2026-01-03" ]
      in
      assert (contains bounded.Tool.stdout "Total matches: 1");
      assert (contains bounded.Tool.stdout "entry=d2");
      assert (not (contains bounded.Tool.stdout "entry=d3"));
      let empty =
        search directory
          [ "query", string "shared-needle"; "session_id", string "empty" ]
      in
      assert (contains empty.Tool.stdout "No matches found.");
      assert (not (contains empty.Tool.stdout "No sessions matched"));
      let missing =
        search directory
          [ "query", string "shared-needle"; "session_id", string "missing" ]
      in
      assert (contains missing.Tool.stdout "No sessions matched");
      assert (contains missing.Tool.stderr "session selector matched no sessions: missing");
      expect_error "session_id must be a string or an array"
        (Session_index.search ~session_dir:directory
           (`Assoc [ "query", string "shared-needle"; "session_id", int 1 ]));
      expect_error "session_id array must not be empty"
        (Session_index.search ~session_dir:directory
           (`Assoc [ "query", string "shared-needle"; "session_id", `List [] ])))

let test_hidden_unicode_session_read_and_index () =
  with_temp_dir (fun directory ->
      let payload = "\xF3\xA0\x81\x8F" in
      write_session directory "poison"
        [ message_line "m1" "user" ("needle" ^ payload ^ "marker")
            "2026-01-01T00:00:00Z" ];
      let session_read =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (`Assoc [ "id", string "poison" ]))
      in
      assert (contains session_read.Tool.stdout "needlemarker");
      assert (not (contains session_read.Tool.stdout payload));
      assert (contains session_read.Tool.stderr "tag-block count=1");
      assert (contains session_read.Tool.stderr "offsets=");
      let searched = search directory [ "query", string "needlemarker" ] in
      assert (contains searched.Tool.stdout "needlemarker");
      assert (not (contains searched.Tool.stdout payload));
      assert (contains searched.Tool.stderr "tag-block count=1");
      assert (contains searched.Tool.stderr "offsets=");
      let searched_again = search directory [ "query", string "needlemarker" ] in
      assert (contains searched_again.Tool.stderr "tag-block count=1");
      assert (contains searched_again.Tool.stderr "offsets=");
      let path = session_path directory "poison" in
      write path
        (read path
       ^ message_line "m2" "user" "later" "2026-01-01T00:00:01Z");
      let after_append = search directory [ "query", string "needlemarker" ] in
      assert (contains after_append.Tool.stderr "tag-block count=1");
      assert (contains after_append.Tool.stderr "offsets="))

let assert_single_zero_width_warning diagnostic =
  assert (count_occurrences diagnostic "warn zero-width count=" = 1);
  assert (contains diagnostic "warn zero-width count=1")

let test_warn_only_unicode_session_read_count () =
  with_temp_dir (fun directory ->
      let zero_width = "\xE2\x80\x8B" in
      write_session directory "warn-read"
        [ message_line "m1" "user" ("needle" ^ zero_width ^ "marker")
            "2026-01-01T00:00:00Z" ];
      let output =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (`Assoc [ "id", string "warn-read" ]))
      in
      assert (contains output.Tool.stdout zero_width);
      assert_single_zero_width_warning output.Tool.stderr)

let test_warn_only_unicode_index_count () =
  with_temp_dir (fun directory ->
      let zero_width = "\xE2\x80\x8B" in
      write_session directory "warn-index"
        [ message_line "m1" "user" ("needle" ^ zero_width ^ "marker")
            "2026-01-01T00:00:00Z" ];
      let output = search directory [ "query", string "needle" ] in
      assert_single_zero_width_warning output.Tool.stderr;
      let db = ok (Session_index.db_path ~session_dir:directory) in
      let path = session_path directory "warn-index" in
      let diagnostics =
        query_text db
          (Printf.sprintf
             "SELECT unicode_diagnostics FROM sources WHERE path = %s"
             (sql_string path))
      in
      assert_single_zero_width_warning diagnostics)

let test_warn_only_unicode_context_count () =
  with_temp_dir (fun directory ->
      let zero_width = "\xE2\x80\x8B" in
      write_session directory "warn-context"
        [ message_line "m1" "user" ("needle" ^ zero_width ^ "marker")
            "2026-01-01T00:00:00Z" ];
      let session =
        ok (Boilerplate.Session.read_file (session_path directory "warn-context"))
      in
      let _, report = ok (Boilerplate.Context.messages_with_report session) in
      assert
        (List.assoc Boilerplate.Hidden_unicode.Zero_width
           report.Boilerplate.Hidden_unicode.class_counts
         = 1))

let test_json_escaped_hidden_unicode_session_read_and_index () =
  with_temp_dir (fun directory ->
      let escaped_line =
        Printf.sprintf
          "{\"type\":\"message\",\"id\":\"m1\",\"parentId\":null,\"timestamp\":\"2026-01-01T00:00:00Z\",\"message\":{\"role\":\"user\",\"content\":\"needle\\uDB40\\uDC4Fmarker\",\"timestamp\":1}}\n"
      in
      write_session directory "escaped" [ escaped_line ];
      let session_read =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (`Assoc [ "id", string "escaped" ]))
      in
      assert (contains session_read.Tool.stdout "needlemarker");
      assert (not (contains session_read.Tool.stdout "\xF3\xA0\x81\x8F"));
      assert (contains session_read.Tool.stderr "tag-block count=1");
      assert (not (contains session_read.Tool.stderr "\xF3\xA0\x81\x8F"));
      let searched = search directory [ "query", string "needlemarker" ] in
      assert (contains searched.Tool.stdout "needlemarker");
      assert (contains searched.Tool.stderr "tag-block count=1");
      let db = ok (Session_index.db_path ~session_dir:directory) in
      let path = session_path directory "escaped" in
      let diagnostics =
        query_text db
          (Printf.sprintf
             "SELECT unicode_diagnostics FROM sources WHERE path = %s"
             (sql_string path))
      in
      assert (contains diagnostics "tag-block count=1");
      let searched_again = search directory [ "query", string "needlemarker" ] in
      assert (contains searched_again.Tool.stderr "tag-block count=1"))

let () =
  Test_support.run_tests
    [ test_pure_helpers;
      test_index_lives_in_session_directory;
      test_index_all_entry_kinds_and_artifacts;
      test_date_filters_and_validation;
      test_search_modes;
      test_search_rejects_invalid_mode;
      test_incremental_append_and_partial_line;
      test_session_rewrite_and_truncation;
      test_equal_size_in_place_rewrite;
      test_incremental_append_after_failed_tail;
      test_header_missing_retries_after_append;
      test_invalid_header_append_is_skipped;
      test_bm25_relevance_ordering;
      test_artifact_trailing_newline;
      test_artifact_change_and_deletion_reconciliation;
      test_empty_message_content_is_skipped;
      test_entry_diagnostic_uses_entry_and_byte_units;
      test_old_schema_cache_is_rebuilt;
      test_invalid_utf8_session_and_artifact;
      test_transient_read_error_retries;
      test_artifact_size_bound;
      test_artifact_aggregate_bound;
      test_reranker_ordering_and_fallback;
      test_busy_refresh_warning;
      test_concurrent_reader_during_writer;
      test_recency_ordering_and_weight_override;
      test_initial_creation_race;
      test_candidate_cap_paging;
      test_session_id_filter;
      test_hidden_unicode_session_read_and_index;
      test_warn_only_unicode_index_count;
      test_warn_only_unicode_session_read_count;
      test_warn_only_unicode_context_count;
      test_json_escaped_hidden_unicode_session_read_and_index ];
  print_endline "test_session_index: ok"
