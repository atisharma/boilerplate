module Memory_runtime = Boilerplate.Memory_runtime
module Recall = Boilerplate.Recall
module Store = Boilerplate.Store
module Session = Boilerplate.Session
module Model = Boilerplate.Model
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
  let path = Filename.temp_file "boilerplate-memory-recall" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat path "cache");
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

let can_read path =
  try
    ignore (read path);
    true
  with _ -> false

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let index_of text fragment =
  let length = String.length fragment in
  let rec loop index =
    if index + length > String.length text then None
    else if String.sub text index length = fragment then Some index
    else loop (index + 1)
  in
  loop 0

let utc_today () =
  let time = Unix.gmtime (Unix.time ()) in
  Printf.sprintf "%04d-%02d-%02d" (time.Unix.tm_year + 1900)
    (time.Unix.tm_mon + 1) time.Unix.tm_mday

let with_cwd directory f =
  let previous = Sys.getcwd () in
  Unix.chdir directory;
  Fun.protect ~finally:(fun () -> Unix.chdir previous) f

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let arguments fields = `Assoc fields
let string value = `String value
let int value = `Int value
let bool value = `Bool value

let memory_read root fields = Memory_runtime.execute_read ~root (arguments fields)
let memory_write root fields = Memory_runtime.execute_write ~root (arguments fields)
let memory_edit root fields = Memory_runtime.execute_edit ~root (arguments fields)
let memory_forget root fields = Memory_runtime.execute_forget ~root (arguments fields)
let memory_delete root fields = Memory_runtime.execute_delete ~root (arguments fields)
let scratchpad root fields = Memory_runtime.execute_scratchpad ~root (arguments fields)
let memory_search root fields = Memory_runtime.execute_search ~root (arguments fields)

let test_memory_read_write_append_overwrite () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let written =
        ok
          (memory_write root
             ["target", string "long_term"; "content", string "first";
              "mode", string "overwrite"])
      in
      assert (contains written.Tool.stdout "MEMORY.md");
      assert (read (Filename.concat root "MEMORY.md") = "first");
      ignore (ok (memory_write root ["target", string "long_term"; "content", string "second"]));
      assert (read (Filename.concat root "MEMORY.md") = "first\n\nsecond");
      let read_back = ok (memory_read root ["target", string "long_term"]) in
      assert (read_back.Tool.stdout = "first\n\nsecond");
      ignore
        (ok
           (memory_write root
              ["target", string "long_term"; "content", string "replacement";
               "mode", string "overwrite"]));
      assert (read (Filename.concat root "MEMORY.md") = "replacement");
      expect_error "mode must be append or overwrite"
        (memory_write root
           ["target", string "long_term"; "content", string "x"; "mode", string "bad"]))

let test_memory_daily_note_file_and_list () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "new-memory" in
      ignore
        (ok
           (memory_write root
              ["target", string "daily"; "date", string "2026-02-28";
               "content", string "daily entry"]));
      assert (read (Filename.concat root "daily/2026-02-28.md") = "daily entry");
      let daily = ok (memory_read root ["target", string "daily"; "date", string "2026-02-28"]) in
      assert (daily.Tool.stdout = "daily entry");
      expect_error "valid YYYY-MM-DD"
        (memory_write root
           ["target", string "daily"; "date", string "2026-02-30"; "content", string "bad"]);
      ignore
        (ok
           (memory_write root
              ["target", string "note"; "path", string "project.md";
               "content", string "note body"]));
      let note = ok (memory_read root ["target", string "note"; "path", string "project.md"]) in
      assert (note.Tool.stdout = "note body");
      let file = ok (memory_read root ["target", string "file"; "path", string "notes/project.md"]) in
      assert (file.Tool.stdout = "note body");
      let dotted = ok (memory_read root ["target", string "file"; "path", string "./notes/project.md"]) in
      assert (dotted.Tool.stdout = "note body");
      let list = ok (memory_read root ["target", string "list"]) in
      assert
        (list.Tool.stdout =
         "Root files:\n(none)\nNotes:\n  notes/project.md\nDaily logs (1 total; recent up to 5):\n  daily/2026-02-28.md\n");
      expect_error "not found" (memory_read root ["target", string "note"; "path", string "missing.md"]))

let test_memory_read_relative_and_symlinked_roots () =
  with_temp_dir (fun directory ->
      let actual = Filename.concat directory "actual" in
      make_dirs actual;
      write (Filename.concat actual "MEMORY.md") "root text";
      let link = Filename.concat directory "linked" in
      Unix.symlink "actual" link;
      with_cwd directory (fun () ->
          let relative =
            ok (memory_read "./actual" ["target", string "long_term"])
          in
          assert (relative.Tool.stdout = "root text");
          let linked =
            ok (memory_read "./linked" ["target", string "long_term"])
          in
          assert (linked.Tool.stdout = "root text")))

let test_memory_rejects_dangling_final_symlink () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs (Filename.concat root "notes");
      let link = Filename.concat root "notes/dangling.md" in
      Unix.symlink "missing-target.md" link;
      expect_error "dangling"
        (memory_write root
           ["target", string "note"; "path", string "dangling.md";
            "content", string "bad"; "mode", string "overwrite"]);
      assert ((Unix.lstat link).Unix.st_kind = Unix.S_LNK);
      expect_error "not found"
        (memory_read root ["target", string "file"; "path", string "notes/dangling.md"]);
      assert (not (Sys.file_exists (Filename.concat root "notes/missing-target.md"))))

let test_memory_missing_root_and_utc_today () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "missing-memory" in
      let listed = ok (memory_read root ["target", string "list"]) in
      assert
        (listed.Tool.stdout =
         "Root files:\n(none)\nNotes:\n(none)\nDaily logs (0 total; recent up to 5):\n  (none)\n");
      assert ((Unix.lstat root).Unix.st_kind = Unix.S_DIR);
      assert ((ok (memory_read root ["target", string "long_term"])).Tool.stdout = "");
      let before = utc_today () in
      ignore (ok (memory_write root ["target", string "daily"; "content", string "today"]));
      let after = utc_today () in
      let before_path = Filename.concat root ("daily/" ^ before ^ ".md") in
      let after_path = Filename.concat root ("daily/" ^ after ^ ".md") in
      assert (Sys.file_exists before_path || Sys.file_exists after_path);
      let path, date =
        if Sys.file_exists before_path then before_path, before else after_path, after
      in
      assert (read path = "today");
      let output =
        ok (memory_read root ["target", string "daily"; "date", string date])
      in
      assert (output.Tool.stdout = "today"))

let test_memory_missing_root_first_use () =
  with_temp_dir (fun directory ->
      let list_root = Filename.concat directory "missing-list" in
      let listed = ok (memory_read list_root ["target", string "list"]) in
      assert
        (listed.Tool.stdout =
         "Root files:\n(none)\nNotes:\n(none)\nDaily logs (0 total; recent up to 5):\n  (none)\n");
      assert (Sys.is_directory list_root);
      let read_root = Filename.concat directory "missing-read" in
      let long_term = ok (memory_read read_root ["target", string "long_term"]) in
      assert (long_term.Tool.stdout = "");
      let scratchpad_read =
        ok (memory_read read_root ["target", string "scratchpad"])
      in
      assert (scratchpad_read.Tool.stdout = "");
      assert (Sys.is_directory read_root);
      expect_error "not found"
        (memory_read read_root ["target", string "file"; "path", string "missing.md"]);
      let scratch_root = Filename.concat directory "missing-scratch" in
      let scratchpad_list = ok (scratchpad scratch_root ["action", string "list"]) in
      assert (scratchpad_list.Tool.stdout = "Scratchpad is empty.\n");
      assert (Sys.is_directory scratch_root);
      let search_root = Filename.concat directory "missing-search" in
      let search = ok (memory_search search_root ["query", string "anything"]) in
      assert (search.Tool.stdout = "No matches found.\n");
      assert (Sys.is_directory search_root))

let boolean value = `Bool value
let strings values = `List (List.map string values)

let scratchpad_ids text =
  let marker = "<!-- scratchpad:" in
  let separator = " --> " in
  let item_id line =
    let rec from_prefixes = function
      | [] -> None
      | prefix :: rest when String.starts_with ~prefix line ->
        let rest_text =
          String.sub line (String.length prefix)
            (String.length line - String.length prefix)
        in
        if String.starts_with ~prefix:marker rest_text then (
          let tail =
            String.sub rest_text (String.length marker)
              (String.length rest_text - String.length marker)
          in
          match index_of tail separator with
          | Some finish -> Some (String.sub tail 0 finish)
          | None -> None)
        else from_prefixes rest
      | _ :: rest -> from_prefixes rest
    in
    from_prefixes ["- [ ] "; "- [x] "; "- [X] "]
  in
  List.filter_map item_id (String.split_on_char '\n' text)

let add_scratchpad root ?id text =
  let fields =
    ["action", string "add"; "text", string text]
    @ (match id with Some id -> ["id", string id] | None -> [])
  in
  ok (scratchpad root fields)

let test_memory_scratchpad_add_list_and_duplicate_text_ids () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let first = add_scratchpad root ~id:"first" "same text" in
      assert (first.Tool.stdout = "added first\n");
      let second = add_scratchpad root ~id:"second" "same text" in
      assert (second.Tool.stdout = "added second\n");
      let path = Filename.concat root "SCRATCHPAD.md" in
      assert
        (read path
        = "- [ ] <!-- scratchpad:first --> same text\n\
           - [ ] <!-- scratchpad:second --> same text\n");
      let listed = ok (scratchpad root ["action", string "list"]) in
      assert (scratchpad_ids listed.Tool.stdout = ["first"; "second"]);
      assert (not (contains listed.Tool.stdout "- [x]"));
      ignore
        (ok
           (scratchpad root
              ["action", string "update"; "id", string "first";
               "done", boolean true]));
      let updated = read path in
      assert (contains updated "- [x] <!-- scratchpad:first --> same text");
      assert (contains updated "- [ ] <!-- scratchpad:second --> same text");
      assert (scratchpad_ids (ok (scratchpad root ["action", string "list"])).Tool.stdout =
              ["first"; "second"]))

let test_memory_scratchpad_update_fields_and_position () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      ignore (add_scratchpad root ~id:"a" "alpha");
      ignore (add_scratchpad root ~id:"b" "beta");
      ignore (add_scratchpad root ~id:"c" "gamma");
      let path = Filename.concat root "SCRATCHPAD.md" in
      ignore
        (ok
           (scratchpad root
              ["action", string "update"; "id", string "a";
               "done", boolean true]));
      assert (contains (read path) "- [x] <!-- scratchpad:a --> alpha");
      ignore
        (ok
           (scratchpad root
              ["action", string "update"; "id", string "a";
               "done", boolean false; "text", string "alpha revised"]));
      let updated = read path in
      assert (contains updated "- [ ] <!-- scratchpad:a --> alpha revised");
      assert (contains updated "<!-- scratchpad:b --> beta");
      ignore
        (ok
           (scratchpad root
              ["action", string "update"; "id", string "b";
               "position", int 0]));
      assert
        (scratchpad_ids (ok (scratchpad root ["action", string "list"])).Tool.stdout =
         ["b"; "a"; "c"]);
      ignore
        (ok
           (scratchpad root
              ["action", string "update"; "id", string "c";
               "position", int 0]));
      assert
        (scratchpad_ids (ok (scratchpad root ["action", string "list"])).Tool.stdout =
         ["c"; "b"; "a"]);
      let before = read path in
      ignore (ok (scratchpad root ["action", string "update"; "id", string "a"]));
      assert (read path = before);
      expect_error "non-negative"
        (scratchpad root
           ["action", string "update"; "id", string "a"; "position", int (-1)]);
      expect_error "less than"
        (scratchpad root
           ["action", string "update"; "id", string "a"; "position", int 3]);
      expect_error "boolean"
        (scratchpad root
           ["action", string "update"; "id", string "a"; "done", string "yes"]);
      expect_error "non-empty"
        (scratchpad root
           ["action", string "update"; "id", string "a"; "text", string " "]);
      expect_error "unknown scratchpad id"
        (scratchpad root
           ["action", string "update"; "id", string "missing"; "done", boolean true]);
      expect_error "id is required"
        (scratchpad root ["action", string "update"; "done", boolean true]);
      assert (read path = before))

let test_memory_scratchpad_remove_one_and_many () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      ignore (add_scratchpad root ~id:"a" "alpha");
      ignore (add_scratchpad root ~id:"b" "beta");
      ignore (add_scratchpad root ~id:"c" "gamma");
      ignore
        (ok
           (scratchpad root
              ["action", string "update"; "id", string "b";
               "done", boolean true]));
      let completed = ok (scratchpad root ["action", string "list"]) in
      assert (contains completed.Tool.stdout "- [x] <!-- scratchpad:b --> beta");
      let removed = ok (scratchpad root ["action", string "remove"; "id", string "b"]) in
      assert (removed.Tool.stdout = "removed b\n");
      assert
        (scratchpad_ids (ok (scratchpad root ["action", string "list"])).Tool.stdout =
         ["a"; "c"]);
      expect_error "unknown scratchpad id"
        (scratchpad root
           ["action", string "remove"; "ids", strings ["a"; "missing"]]);
      assert
        (scratchpad_ids (ok (scratchpad root ["action", string "list"])).Tool.stdout =
         ["a"; "c"]);
      List.iter
        (fun id ->
          ignore
            (ok
               (scratchpad root
                  ["action", string "update"; "id", string id;
                   "done", boolean true])))
        ["a"; "c"];
      let removed =
        ok
          (scratchpad root
             ["action", string "remove"; "ids", strings ["a"; "c"]])
      in
      assert (removed.Tool.stdout = "removed 2 item(s)\n");
      assert
        ((ok (scratchpad root ["action", string "list"])).Tool.stdout =
         "Scratchpad is empty.\n");
      let path = Filename.concat root "SCRATCHPAD.md" in
      assert (read path = "");
      expect_error "unknown scratchpad id"
        (scratchpad root ["action", string "remove"; "id", string "missing"]);
      expect_error "at least one"
        (scratchpad root ["action", string "remove"; "ids", strings []]);
      expect_error "array of strings"
        (scratchpad root ["action", string "remove"; "ids", string "a"]);
      expect_error "either id or ids"
        (scratchpad root
           ["action", string "remove"; "id", string "a"; "ids", strings ["a"]]);
      assert (read path = ""))

let test_memory_scratchpad_legacy_migration_and_unrelated_content () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs root;
      let path = Filename.concat root "SCRATCHPAD.md" in
      let legacy = "# queue\n- [ ] repeat\n- [X] repeat\nnotes\n" in
      write path legacy;
      let first = ok (scratchpad root ["action", string "list"]) in
      let ids = scratchpad_ids first.Tool.stdout in
      assert (List.length ids = 2);
      assert (String.starts_with ~prefix:"legacy-2-" (List.nth ids 0));
      assert (String.starts_with ~prefix:"legacy-3-" (List.nth ids 1));
      let migrated = read path in
      assert (contains migrated "# queue\n");
      assert (contains migrated "notes\n");
      let second = ok (scratchpad root ["action", string "list"]) in
      assert (second.Tool.stdout = first.Tool.stdout);
      assert (read path = migrated);
      let other_root = Filename.concat directory "other-memory" in
      make_dirs other_root;
      write (Filename.concat other_root "SCRATCHPAD.md") legacy;
      let other = ok (scratchpad other_root ["action", string "list"]) in
      assert (scratchpad_ids other.Tool.stdout = ids);
      ignore
        (ok
           (scratchpad root
              ["action", string "update"; "id", string (List.nth ids 1);
               "done", boolean false]));
      assert (contains (read path) "- [ ]");
      ignore (add_scratchpad root ~id:"new" "new item");
      ignore
        (ok
           (scratchpad root
              ["action", string "remove"; "id", string (List.nth ids 0)]));
      let remaining = read path in
      assert (contains remaining "# queue\n");
      assert (contains remaining "notes\n");
      assert (contains remaining "new item");
      assert (not (contains remaining (List.nth ids 0)));
      let no_newline_root = Filename.concat directory "no-newline-memory" in
      make_dirs no_newline_root;
      let no_newline_path =
        Filename.concat no_newline_root "SCRATCHPAD.md"
      in
      write no_newline_path "# heading\n- [ ] old item";
      let no_newline_list =
        ok (scratchpad no_newline_root ["action", string "list"])
      in
      let no_newline_id =
        List.hd (scratchpad_ids no_newline_list.Tool.stdout)
      in
      ignore
        (ok
           (scratchpad no_newline_root
              ["action", string "remove"; "id", string no_newline_id]));
      assert (read no_newline_path = "# heading\n"))

let test_memory_scratchpad_validation_and_removed_actions () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      List.iter
        (fun action ->
          expect_error "action must be list, add, update, or remove"
            (scratchpad root ["action", string action; "text", string "old"]))
        ["done"; "undo"; "clear_done"; "edit"; "delete"];
      expect_error "text is required"
        (scratchpad root ["action", string "add"]);
      expect_error "non-empty"
        (scratchpad root ["action", string "add"; "text", string " "]);
      expect_error "one line"
        (scratchpad root ["action", string "add"; "text", string "bad\nline"]);
      expect_error "text must be a string"
        (scratchpad root ["action", string "add"; "text", int 1]);
      expect_error "id must be a string"
        (scratchpad root
           ["action", string "add"; "text", string "x"; "id", int 1]);
      expect_error "non-empty"
        (scratchpad root
           ["action", string "add"; "text", string "x"; "id", string " "]);
      ignore (add_scratchpad root ~id:"same" "one");
      expect_error "already exists"
        (scratchpad root
           ["action", string "add"; "text", string "two"; "id", string "same"]);
      let path = Filename.concat root "SCRATCHPAD.md" in
      write path
        ("- [ ] <!-- scratchpad:duplicate --> one\n\
          - [x] <!-- scratchpad:duplicate --> two\n");
      let duplicate_before = read path in
      expect_error "ambiguous scratchpad id"
        (scratchpad root ["action", string "list"]);
      assert (read path = duplicate_before))

let test_memory_scratchpad_missing_root () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "missing" in
      let output = ok (scratchpad root ["action", string "list"]) in
      assert (output.Tool.stdout = "Scratchpad is empty.\n");
      let path = Filename.concat root "SCRATCHPAD.md" in
      assert (Sys.file_exists path);
      assert (read path = "");
      ignore (add_scratchpad root "first");
      assert (List.length (scratchpad_ids (read path)) = 1))

let test_memory_scratchpad_concurrent_processes () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      ignore (add_scratchpad root ~id:"initial-a" "a");
      ignore (add_scratchpad root ~id:"initial-b" "b");
      let spawn index =
        let pid = Unix.fork () in
        if pid = 0 then (
          try
            let own = if index = 0 then "initial-a" else "initial-b" in
            ignore
              (ok
                 (scratchpad root
                    ["action", string "update"; "id", string own;
                     "done", boolean true]));
            for item = 1 to 8 do
              ignore
                (add_scratchpad root
                   (Printf.sprintf "child-%d-%d" index item))
            done;
            Unix._exit 0
          with _ -> Unix._exit 1)
        else pid
      in
      let first = spawn 0 in
      let second = spawn 1 in
      let status pid = match Unix.waitpid [] pid with _, status -> status in
      assert (status first = Unix.WEXITED 0);
      assert (status second = Unix.WEXITED 0);
      let listed = ok (scratchpad root ["action", string "list"]) in
      let ids = scratchpad_ids listed.Tool.stdout in
      assert (List.length ids = 18);
      assert (List.length (List.sort_uniq String.compare ids) = 18);
      let persisted = read (Filename.concat root "SCRATCHPAD.md") in
      assert (contains persisted "- [x] <!-- scratchpad:initial-a --> a");
      assert (contains persisted "- [x] <!-- scratchpad:initial-b --> b");
      for index = 0 to 1 do
        for item = 1 to 8 do
          assert
            (contains persisted
               (Printf.sprintf "child-%d-%d" index item))
        done
      done)

let test_memory_target_lock_serializes_writers () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let spawn index =
        let pid = Unix.fork () in
        if pid = 0 then (
          try
            for item = 1 to 8 do
              ignore
                (ok
                   (memory_write root
                      ["target", string "long_term";
                       "content",
                       string (Printf.sprintf "child-%d-%d" index item)]))
            done;
            Unix._exit 0
          with _ -> Unix._exit 1)
        else pid
      in
      let pids = List.init 2 spawn in
      List.iter
        (fun pid ->
          let _, status = Unix.waitpid [] pid in
          assert (status = Unix.WEXITED 0))
        pids;
      let persisted = read (Filename.concat root "MEMORY.md") in
      for index = 0 to 1 do
        for item = 1 to 8 do
          assert
            (contains persisted
               (Printf.sprintf "child-%d-%d" index item))
        done
      done)

let test_memory_exact_change_lock_serializes_writers () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let path = Filename.concat root "MEMORY.md" in
      write path "alpha beta";
      let spawn index =
        let pid = Unix.fork () in
        if pid = 0 then (
          try
            let old_text = if index = 0 then "alpha" else "beta" in
            ignore
              (ok
                 (memory_forget root
                    ["target", string "long_term"; "oldText", string old_text]));
            Unix._exit 0
          with _ -> Unix._exit 1)
        else pid
      in
      let pids = List.init 2 spawn in
      List.iter
        (fun pid ->
          let _, status = Unix.waitpid [] pid in
          assert (status = Unix.WEXITED 0))
        pids;
      let persisted = read path in
      assert (not (contains persisted "alpha"));
      assert (not (contains persisted "beta")))

let test_memory_scratchpad_stale_lock_requires_manual_removal () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs root;
      let lock = Filename.concat root ".SCRATCHPAD.md.lock" in
      write lock "stale";
      expect_error "timed out waiting for scratchpad lock"
        (scratchpad root ["action", string "list"]);
      assert (Sys.file_exists lock);
      Unix.unlink lock;
      let output = ok (scratchpad root ["action", string "list"]) in
      assert (output.Tool.stdout = "Scratchpad is empty.\n");
      assert (not (Sys.file_exists lock)))

let test_memory_search_matching_and_bounds () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      write (Filename.concat root "MEMORY.md") "A match here\nmatching is different\n";
      write (Filename.concat root "notes/topic.md") "matches elsewhere";
      write (Filename.concat root "daily/2026-01-02.md") "MATCH upper";
      write (Filename.concat root ".hidden.md") "match hidden";
      let result = ok (memory_search root ["query", string "match"]) in
      assert (contains result.Tool.stdout "MEMORY.md:1");
      assert (contains result.Tool.stdout "notes/topic.md:1");
      assert (contains result.Tool.stdout "daily/2026-01-02.md:1");
      assert (not (contains result.Tool.stdout "hidden"));
      assert (not (contains result.Tool.stdout "matching is different"));
      let limited = ok (memory_search root ["query", string "match"; "limit", int 1]) in
      assert (List.length (List.filter (fun line -> line <> "") (String.split_on_char '\n' limited.Tool.stdout)) = 1);
      let none = ok (memory_search root ["query", string "absent"]) in
      assert (none.Tool.stdout = "No matches found.\n");
      expect_error "between 1 and 20" (memory_search root ["query", string "match"; "limit", int 0]);
      expect_error "non-empty" (memory_search root ["query", string " "]))

let test_memory_search_diagnoses_escaping_symlink () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let outside = Filename.concat directory "outside" in
      make_dirs outside;
      let secret = Filename.concat outside "secret.md" in
      write secret "outside secret match";
      write (Filename.concat root "safe.md") "safe match";
      Unix.symlink secret (Filename.concat root "escape.md");
      let result = ok (memory_search root ["query", string "match"]) in
      assert (contains result.Tool.stdout "safe.md:1");
      assert (not (contains result.Tool.stdout "outside secret"));
      assert (contains result.Tool.stderr "escape.md");
      assert (contains result.Tool.stderr "escapes");
      assert (read secret = "outside secret match"))

let test_memory_search_follows_confined_symlink () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      write (Filename.concat root "actual.md") "inside match";
      Unix.symlink "actual.md" (Filename.concat root "alias.md");
      let result = ok (memory_search root ["query", string "match"]) in
      assert (contains result.Tool.stdout "actual.md:1");
      assert (contains result.Tool.stdout "alias.md:1");
      assert (result.Tool.stderr = ""))

let test_memory_rejects_path_for_fixed_targets () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      expect_error "path is not allowed for this memory target"
        (memory_read root ["target", string "long_term"; "path", string "other.md"]);
      expect_error "path is not allowed for this memory target"
        (memory_read root ["target", string "daily"; "path", string "other.md"]);
      expect_error "path is not allowed for this memory target"
        (memory_write root
           ["target", string "long_term"; "path", string "other.md";
            "content", string "content"]);
      expect_error "path is not allowed for this memory target"
        (memory_edit root
           ["target", string "daily"; "path", string "other.md";
            "oldText", string "old"; "newText", string "new"]);
      expect_error "path is not allowed for this memory target"
        (memory_delete root
           ["target", string "long_term"; "path", string "other.md";
            "confirm", bool true]))

let test_memory_rejects_unsafe_paths_and_preserves_mode () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let outside = Filename.concat directory "outside" in
      make_dirs outside;
      let secret = Filename.concat outside "secret.md" in
      write secret "secret";
      make_dirs root;
      Unix.symlink secret (Filename.concat root "link.md");
      Unix.symlink outside (Filename.concat root "escape");
      make_dirs (Filename.concat root "notes");
      Unix.symlink outside (Filename.concat root "notes/escape");
      expect_error "escapes" (memory_read root ["target", string "file"; "path", string "link.md"]);
      expect_error "traversal" (memory_read root ["target", string "file"; "path", string "../outside/secret.md"]);
      expect_error "relative" (memory_read root ["target", string "file"; "path", string secret]);
      expect_error "escapes"
        (memory_read root ["target", string "file"; "path", string "escape"]);
      Unix.mkdir (Filename.concat root "real-directory") 0o755;
      expect_error "not a regular file"
        (memory_read root ["target", string "file"; "path", string "real-directory"]);
      expect_error "symbolic links"
        (memory_write root
           ["target", string "note"; "path", string "escape/secret.md"; "content", string "bad"]);
      assert (read secret = "secret");
      let path = Filename.concat root "MEMORY.md" in
      ignore (ok (memory_write root ["target", string "long_term"; "content", string "old"]));
      Unix.chmod path 0o640;
      ignore (ok (memory_write root ["target", string "long_term"; "content", string "new"]));
      assert ((Unix.lstat path).Unix.st_perm = 0o640);
      assert (read path = "old\n\nnew");
      let temporary =
        Array.to_list (Sys.readdir root)
        |> List.filter (fun name -> String.starts_with ~prefix:".memory" name)
      in
      assert (temporary = []);
      let link = Filename.concat root "notes/current.md" in
      Unix.symlink "../MEMORY.md" link;
      ignore
        (ok
           (memory_write root
              ["target", string "note"; "path", string "current.md";
               "content", string "via-link"; "mode", string "overwrite"]));
      assert (read path = "via-link");
      assert ((Unix.lstat link).Unix.st_kind = Unix.S_LNK);
      let escape_link = Filename.concat root "notes/escape.md" in
      Unix.symlink secret escape_link;
      expect_error "escapes"
        (memory_write root
           ["target", string "note"; "path", string "escape.md"; "content", string "bad"]);
      assert (read secret = "secret"))

let test_memory_read_and_write_bounds () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs root;
      write (Filename.concat root "huge.md") (String.make (1024 * 1024 + 1) 'x');
      write (Filename.concat root "small.md") "match small";
      let searched = ok (memory_search root ["query", string "match"]) in
      assert (contains searched.Tool.stdout "small.md:1");
      assert searched.Tool.truncated;
      assert (contains searched.Tool.stderr "size bound");
      expect_error "exceeds"
        (memory_read root ["target", string "file"; "path", string "huge.md"]);
      expect_error "content exceeds"
        (memory_write root
           ["target", string "long_term"; "content", string (String.make (1024 * 1024 + 1) 'x')]))

let test_memory_search_skips_unreadable_file () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs root;
      let unreadable = Filename.concat root "unreadable.md" in
      write unreadable "match hidden";
      write (Filename.concat root "readable.md") "match visible";
      Unix.chmod unreadable 0o000;
      let readable_during_search = can_read unreadable in
      let result = memory_search root ["query", string "match"] in
      Unix.chmod unreadable 0o600;
      let output = ok result in
      assert (contains output.Tool.stdout "readable.md:1");
      assert ((contains output.Tool.stdout "unreadable") = readable_during_search);
      if not readable_during_search then
        assert (contains output.Tool.stderr "unreadable"))

let test_memory_missing_root_search_and_scratchpad () =
  with_temp_dir (fun directory ->
      let search_root = Filename.concat directory "missing-search" in
      let searched = ok (memory_search search_root ["query", string "anything"]) in
      assert (searched.Tool.stdout = "No matches found.\n");
      assert ((Unix.lstat search_root).Unix.st_kind = Unix.S_DIR);
      let scratch_root = Filename.concat directory "missing-scratch" in
      let listed = ok (scratchpad scratch_root ["action", string "list"]) in
      assert (listed.Tool.stdout = "Scratchpad is empty.\n");
      assert ((Unix.lstat scratch_root).Unix.st_kind = Unix.S_DIR))

let test_memory_edit_preserves_bytes_mode_and_bounds_output () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let path = Filename.concat root "notes/topic.md" in
      write path "first\r\nold entry\nlast-no-newline";
      Unix.chmod path 0o640;
      let output =
        ok
          (memory_edit root
             ["target", string "note"; "path", string "topic.md";
              "oldText", string "old"; "newText", string "new"])
      in
      assert (contains output.Tool.stdout "edited notes/topic.md: replaced 1 occurrence(s)");
      assert (contains output.Tool.stdout "first at line 2");
      assert (contains output.Tool.stdout "old=\"old\" new=\"new\"");
      assert (not (contains output.Tool.stdout "first\r\n"));
      assert (read path = "first\r\nnew entry\nlast-no-newline");
      assert ((Unix.lstat path).Unix.st_perm = 0o640);
      let long_old = String.make 500 'x' in
      let long_new = String.make 500 'y' in
      write path long_old;
      let bounded =
        ok
          (memory_edit root
             ["target", string "note"; "path", string "topic.md";
              "oldText", string long_old; "newText", string long_new])
      in
      assert (String.length bounded.Tool.stdout < 1200);
      assert (contains bounded.Tool.stdout "...");
      assert (not (contains bounded.Tool.stdout long_old)))

let test_memory_edit_replace_all_and_empty_new_text () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let path = Filename.concat root "MEMORY.md" in
      write path "old old\nold";
      let output =
        ok
          (memory_edit root
             ["target", string "long_term"; "oldText", string "old";
              "newText", string ""; "replaceAll", bool true])
      in
      assert (contains output.Tool.stdout "replaced 3 occurrence(s)");
      assert (read path = " \n"))

let test_memory_edit_rejects_invalid_matches_without_change () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let path = Filename.concat root "notes/topic.md" in
      write path "old old\nkeep";
      expect_error "occurs 2 times"
        (memory_edit root
           ["target", string "note"; "path", string "topic.md";
            "oldText", string "old"; "newText", string "new"]);
      assert (read path = "old old\nkeep");
      expect_error "not found"
        (memory_edit root
           ["target", string "note"; "path", string "topic.md";
            "oldText", string "absent"; "newText", string "new"]);
      expect_error "non-empty"
        (memory_edit root
           ["target", string "note"; "path", string "topic.md";
            "oldText", string ""; "newText", string "new"]);
      expect_error "newText must be a string"
        (memory_edit root
           ["target", string "note"; "path", string "topic.md";
            "oldText", string "old"]);
      expect_error "replaceAll must be a boolean"
        (memory_edit root
           ["target", string "note"; "path", string "topic.md";
            "oldText", string "old"; "newText", string "new";
            "replaceAll", int 1]);
      expect_error "updated file exceeds"
        (memory_edit root
           ["target", string "note"; "path", string "topic.md";
            "oldText", string "keep";
            "newText", string (String.make (1024 * 1024 + 1) 'z')]);
      assert (read path = "old old\nkeep");
      expect_error "not found"
        (memory_edit root
           ["target", string "note"; "path", string "missing.md";
            "oldText", string "old"; "newText", string "new"]);
      assert (not (Sys.file_exists (Filename.concat root "notes/missing.md"))))

let test_memory_forget_removes_text_and_updates_read_search () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let path = Filename.concat root "notes/topic.md" in
      let other_path = Filename.concat root "notes/other.md" in
      let daily_path = Filename.concat root "daily/2026-12-22.md" in
      write path "keep\nforget-me\nother";
      write other_path "other entry";
      write daily_path "daily entry";
      let output =
        ok
          (memory_forget root
             ["target", string "note"; "path", string "topic.md";
              "oldText", string "forget-me"])
      in
      assert (contains output.Tool.stdout "forgot notes/topic.md: removed 1 occurrence(s)");
      assert (read path = "keep\n\nother");
      let read_back = ok (memory_read root ["target", string "note"; "path", string "topic.md"]) in
      assert (not (contains read_back.Tool.stdout "forget-me"));
      let searched = ok (memory_search root ["query", string "forget-me"]) in
      assert (searched.Tool.stdout = "No matches found.\n");
      assert (read other_path = "other entry");
      assert (read daily_path = "daily entry");
      let all_path = Filename.concat root "notes/all.md" in
      write all_path "old old";
      let all =
        ok
          (memory_forget root
             ["target", string "note"; "path", string "all.md";
              "oldText", string "old"; "replaceAll", bool true])
      in
      assert (contains all.Tool.stdout "removed 2 occurrence(s)");
      assert (read all_path = " ");
      expect_error "replaceAll must be a boolean"
        (memory_forget root
           ["target", string "note"; "path", string "all.md";
            "oldText", string "old"; "replaceAll", int 1]);
      assert (read all_path = " ");
      expect_error "not found"
        (memory_forget root
           ["target", string "note"; "path", string "all.md";
            "oldText", string "absent"]);
      expect_error "non-empty"
        (memory_forget root
           ["target", string "note"; "path", string "all.md";
            "oldText", string ""]);
      write all_path "old old";
      expect_error "occurs 2 times"
        (memory_forget root
           ["target", string "note"; "path", string "all.md";
            "oldText", string "old"]);
      assert (read all_path = "old old"))

let test_memory_delete_requires_confirmation_and_preserves_other_entries () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let memory_path = Filename.concat root "MEMORY.md" in
      let note_path = Filename.concat root "notes/a.md" in
      let other_path = Filename.concat root "notes/b.md" in
      let daily_path = Filename.concat root "daily/2026-12-22.md" in
      write memory_path "long term";
      write note_path "note a";
      write other_path "note b";
      write daily_path "daily";
      expect_error "confirm must be true"
        (memory_delete root ["target", string "note"; "path", string "a.md"]);
      expect_error "confirm must be true"
        (memory_delete root
           ["target", string "note"; "path", string "a.md"; "confirm", bool false]);
      expect_error "confirm must be a boolean"
        (memory_delete root
           ["target", string "note"; "path", string "a.md"; "confirm", int 1]);
      assert (read note_path = "note a");
      let deleted =
        ok
          (memory_delete root
             ["target", string "note"; "path", string "a.md"; "confirm", bool true])
      in
      assert (deleted.Tool.stdout = "deleted notes/a.md\n");
      assert (not (Sys.file_exists note_path));
      assert (read other_path = "note b");
      assert (read daily_path = "daily");
      assert (read memory_path = "long term");
      expect_error "not found"
        (memory_delete root
           ["target", string "note"; "path", string "a.md"; "confirm", bool true]);
      ignore
        (ok
           (memory_write root
              ["target", string "long_term"; "content", string "overwritten";
               "mode", string "overwrite"]));
      assert (Sys.file_exists memory_path);
      assert (read memory_path = "overwritten");
      ignore
        (ok
           (memory_edit root
              ["target", string "long_term"; "oldText", string "overwritten";
               "newText", string ""]));
      assert (Sys.file_exists memory_path);
      assert (read memory_path = "");
      ignore
        (ok
           (memory_delete root
              ["target", string "long_term"; "confirm", bool true]));
      assert (not (Sys.file_exists memory_path));
      assert (read other_path = "note b");
      assert (read daily_path = "daily");
      ignore
        (ok
           (memory_delete root
              ["target", string "daily"; "date", string "2026-12-22";
               "confirm", bool true]));
      assert (not (Sys.file_exists daily_path));
      assert (read other_path = "note b");
      let missing_root = Filename.concat directory "missing-root" in
      expect_error "No such file"
        (memory_delete missing_root
           ["target", string "long_term"; "confirm", bool true]);
      assert (not (Sys.file_exists missing_root)))

let test_memory_delete_strips_hidden_path () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let note_path = Filename.concat root "notes/a.md" in
      write note_path "note";
      let payload = "\xF3\xA0\x81\x8F" in
      let deleted =
        ok
          (memory_delete root
             ["target", string "note"; "path", string ("a" ^ payload ^ ".md");
              "confirm", bool true])
      in
      assert (deleted.Tool.stdout = "deleted notes/a.md\n");
      assert (contains deleted.Tool.stderr "tag-block count=1");
      assert (not (Sys.file_exists note_path)))

let test_memory_delete_error_reports_hidden_path () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs (Filename.concat root "notes");
      let payload = "\xF3\xA0\x81\x8F" in
      match
        memory_delete root
          ["target", string "note"; "path", string ("missing" ^ payload ^ ".md");
           "confirm", bool true]
      with
      | Ok _ -> failwith "expected hidden-path deletion to fail"
      | Error error ->
        assert (not (contains error payload));
        assert (contains error "missing.md");
        assert (contains error "tag-block count=1"))

let test_memory_mutations_reject_unsafe_paths () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let outside = Filename.concat directory "outside" in
      let secret = Filename.concat outside "secret.md" in
      write secret "secret";
      make_dirs (Filename.concat root "notes");
      Unix.symlink secret (Filename.concat root "notes/escape.md");
      Unix.symlink outside (Filename.concat root "notes/escape-dir");
      let edit_args path =
        ["target", string "note"; "path", string path;
         "oldText", string "secret"; "newText", string "changed"]
      in
      expect_error "escapes" (memory_edit root (edit_args "escape.md"));
      expect_error "escapes"
        (memory_forget root
           ["target", string "note"; "path", string "escape.md";
            "oldText", string "secret"]);
      expect_error "escapes"
        (memory_delete root
           ["target", string "note"; "path", string "escape.md";
            "confirm", bool true]);
      expect_error "escapes" (memory_edit root (edit_args "escape-dir/secret.md"));
      expect_error "traversal" (memory_edit root (edit_args "../outside/secret.md"));
      assert (read secret = "secret");
      let memory_path = Filename.concat root "MEMORY.md" in
      write memory_path "old";
      let link = Filename.concat root "notes/current.md" in
      Unix.symlink "../MEMORY.md" link;
      ignore
        (ok
           (memory_edit root
              ["target", string "note"; "path", string "current.md";
               "oldText", string "old"; "newText", string "new"]));
      assert (read memory_path = "new");
      assert ((Unix.lstat link).Unix.st_kind = Unix.S_LNK))

let make_session session_dir id messages =
  let store = Store.jsonl ~session_dir in
  ignore (ok (store.create ~id ~cwd:"/tmp/work"));
  List.iter
    (fun (role, text) -> ignore (ok (store.append_message ~id ~role ~text)))
    messages;
  store

let test_session_list_search_and_read () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "alpha" ["user", "needle in session"; "assistant", "reply"] in
      let _ = make_session directory "sub-1" ["user", "subagent needle"] in
      write (Filename.concat directory "alpha.workspace/note.txt") "needle in workspace";
      write (Filename.concat directory "sub-1.workspace/deep/artifact.md") "subagent artifact needle";
      write (Filename.concat directory "alpha.workspace/.hidden.txt") "needle hidden";
      write (Filename.concat directory "alpha.workspace/binary.dat") "needle\001binary";
      write (Filename.concat directory "broken.jsonl") "not json\n";
      let _ = make_session directory "original" ["user", "safe"] in
      Unix.rename
        (Filename.concat directory "original.jsonl")
        (Filename.concat directory "mismatch.jsonl");
      Unix.utimes (Filename.concat directory "alpha.jsonl") 10. 10.;
      Unix.utimes (Filename.concat directory "sub-1.jsonl") 20. 20.;
      let listed = ok (Recall.execute_session_list ~session_dir:directory (arguments [])) in
      assert (contains listed.Tool.stdout "id=sub-1");
      assert (contains listed.Tool.stdout "id=alpha");
      assert (index_of listed.Tool.stdout "id=sub-1" < index_of listed.Tool.stdout "id=alpha");
      assert (contains listed.Tool.stdout "entries=2");
      assert (contains listed.Tool.stderr "skipped session broken");
      assert (contains listed.Tool.stderr "skipped session mismatch");
      assert (contains listed.Tool.stdout "id=mismatch");
      assert (contains listed.Tool.stdout "entries=?");
      let found =
        ok (Recall.execute_session_search ~session_dir:directory (arguments ["query", string "NEEDLE"; "limit", int 20]))
      in
      assert (contains found.Tool.stdout "session:alpha entry=");
      assert (contains found.Tool.stdout "offset=0");
      assert (contains found.Tool.stdout "workspace:alpha/note.txt:1");
      assert (contains found.Tool.stdout "workspace:sub-1/deep/artifact.md:1");
      assert (contains found.Tool.stderr "skipped session broken");
      assert (not (contains found.Tool.stdout "hidden"));
      assert (not (contains found.Tool.stdout "binary.dat"));
      let one =
        ok (Recall.execute_session_read ~session_dir:directory
              (arguments ["id", string "alpha"; "offset", int 1; "limit", int 1]))
      in
      assert (contains one.Tool.stdout "raw offset=1");
      assert (contains one.Tool.stdout "kind=message");
      assert (not (contains one.Tool.stdout "raw offset=0"));
      let beyond =
        ok (Recall.execute_session_read ~session_dir:directory
              (arguments ["id", string "alpha"; "offset", int 99]))
      in
      assert (contains beyond.Tool.stdout "No entries at raw offset 99");
      assert (contains beyond.Tool.stdout "total raw entries: 2");
      expect_error "valid session id"
        (Recall.execute_session_read ~session_dir:directory (arguments ["id", string "../alpha"]));
      expect_error "between 1 and 50"
        (Recall.execute_session_read ~session_dir:directory (arguments ["id", string "alpha"; "limit", int 0])))

let test_session_read_output_bound () =
  with_temp_dir (fun directory ->
      let _ =
        make_session directory "large" ["user", String.make (20 * 1024) 'x']
      in
      let output =
        ok (Recall.execute_session_read ~session_dir:directory (arguments ["id", string "large"]))
      in
      assert output.Tool.truncated;
      assert (String.length output.Tool.stdout <= 1024 * 1024);
      assert (contains output.Tool.stdout "[output truncated]"))

let test_session_read_tail_selects_last_message () =
  with_temp_dir (fun directory ->
      let store = make_session directory "tail" ["user", "first"; "assistant", "last reply"] in
      ignore (ok (store.append_usage ~id:"tail" ~model_calls:1 ~usage:Model.empty_usage));
      let output =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (arguments ["id", string "tail"; "tail", bool true]))
      in
      assert (contains output.Tool.stdout "last reply");
      assert (not (contains output.Tool.stdout "first"));
      assert (contains output.Tool.stdout "Raw entry range: 1..1");
      expect_error "tail cannot be combined"
        (Recall.execute_session_read ~session_dir:directory
           (arguments ["id", string "tail"; "tail", bool true; "offset", int 0]));
      expect_error "tail cannot be combined"
        (Recall.execute_session_read ~session_dir:directory
           (arguments ["id", string "tail"; "tail", bool true; "limit", int 1]));
      expect_error "tail cannot be combined"
        (Recall.execute_session_read ~session_dir:directory
           (arguments ["id", string "tail"; "tail", bool true; "entry_id", string "x"]));
      let core =
        ok
          (Recall.read_session ~tail:true ~session_dir:directory ~id:"tail"
             ~entry_id:None ~offset:None ~limit:None)
      in
      assert (contains core.Tool.stdout "last reply");
      assert (contains core.Tool.stdout "Raw entry range: 1..1");
      let _ = make_session directory "empty" [] in
      let empty =
        ok
          (Recall.read_session ~tail:true ~session_dir:directory ~id:"empty"
             ~entry_id:None ~offset:None ~limit:None)
      in
      assert (contains empty.Tool.stdout "No message entries"))

let test_session_search_file_bound () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "alpha" ["user", "safe"] in
      for index = 0 to 104 do
        let text = if index = 104 then "needle last" else "safe" in
        write
          (Filename.concat directory
             (Printf.sprintf "alpha.workspace/artifact-%03d.txt" index))
          text
      done;
      let output =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "needle"; "limit", int 20]))
      in
      assert output.Tool.truncated;
      assert (not (contains output.Tool.stdout "artifact-104"));
      assert (contains output.Tool.stderr "bounds"))

let test_session_search_skips_unreadable_artifact () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "alpha" ["user", "safe"] in
      let unreadable = Filename.concat directory "alpha.workspace/unreadable.txt" in
      write unreadable "needle hidden";
      write (Filename.concat directory "alpha.workspace/readable.txt") "needle visible";
      Unix.chmod unreadable 0o000;
      let readable_during_search = can_read unreadable in
      let result =
        Recall.execute_session_search ~session_dir:directory
          (arguments ["query", string "needle"])
      in
      Unix.chmod unreadable 0o600;
      let output = ok result in
      assert (contains output.Tool.stdout "workspace:alpha/readable.txt:1");
      assert ((contains output.Tool.stdout "unreadable") = readable_during_search);
      if not readable_during_search then
        assert (contains output.Tool.stderr "unreadable"))

let test_session_search_nested_bounds_skip_later_workspaces () =
  with_temp_dir (fun directory ->
      for index = 0 to 59 do
        write
          (Filename.concat directory
             (Printf.sprintf "a.workspace/nested-one/file-%02d.txt" index))
          "safe";
        write
          (Filename.concat directory
             (Printf.sprintf "a.workspace/nested-two/file-%02d.txt" index))
          "safe"
      done;
      let blocked = Filename.concat directory "b.workspace/blocked" in
      make_dirs blocked;
      write (Filename.concat blocked "secret.txt") "needle";
      Unix.chmod blocked 0o000;
      let blocked_readable = can_read (Filename.concat blocked "secret.txt") in
      let result =
        Recall.execute_session_search ~session_dir:directory
          (arguments ["query", string "needle"])
      in
      Unix.chmod blocked 0o755;
      let output = ok result in
      assert output.Tool.truncated;
      assert (not (contains output.Tool.stdout "needle"));
      if not blocked_readable then (
        assert (not (contains output.Tool.stderr "b.workspace"));
        assert (not (contains output.Tool.stderr "blocked"))))

let test_session_search_no_matches_and_bounds () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "alpha" ["user", "one"; "user", "two"] in
      let none =
        ok (Recall.execute_session_search ~session_dir:directory (arguments ["query", string "absent"]))
      in
      assert (none.Tool.stdout = "No matches found.\nTotal matches: 0\nPage 1\n");
      expect_error "between 1 and 20"
        (Recall.execute_session_search ~session_dir:directory
           (arguments ["query", string "one"; "limit", int 21])))

let test_session_search_zero_matches_beyond_page_one () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "empty" ["user", "safe"] in
      let output =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "absent"; "page", int 2]))
      in
      assert
        (output.Tool.stdout =
         "Total matches: 0\nPage 2 is beyond the available range; no pages are available.\n");
      assert output.Tool.truncated)

let test_session_search_candidate_cap_keeps_high_scores () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "ranking" ["user", "safe"] in
      write
        (Filename.concat directory "ranking.workspace/a.txt")
        (String.concat "\n" (List.init 500 (fun _ -> "needle")));
      write (Filename.concat directory "ranking.workspace/z.txt")
        "needle needle needle";
      let output =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "needle"; "limit", int 1]))
      in
      assert (contains output.Tool.stdout "workspace:ranking/z.txt:1");
      assert (contains output.Tool.stdout "needle needle needle");
      assert
        (String.starts_with ~prefix:"Total matches: 501\nPage 1\n"
           output.Tool.stdout);
      assert (contains output.Tool.stderr "candidate cap");
      assert output.Tool.truncated)

let test_session_search_snippet_preserves_utf8 () =
  with_temp_dir (fun directory ->
      let valid_utf8 text =
        let length = String.length text in
        let rec loop index =
          if index = length then true
          else
            let decoded = String.get_utf_8_uchar text index in
            Uchar.utf_decode_is_valid decoded
            && loop (index + Uchar.utf_decode_length decoded)
        in
        loop 0
      in
      let _ = make_session directory "unicode" ["user", "safe"] in
      let emoji = "\xF0\x9F\x98\x80" in
      let text =
        String.concat "" (List.init 100 (fun _ -> emoji))
        ^ "needle"
        ^ String.concat "" (List.init 100 (fun _ -> emoji))
      in
      write (Filename.concat directory "unicode.workspace/note.txt") text;
      let output =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "needle"]))
      in
      assert (String.length output.Tool.stdout < String.length text);
      assert (contains output.Tool.stdout "needle");
      assert (valid_utf8 output.Tool.stdout))

let test_session_read_raw_entries_before_compaction () =
  with_temp_dir (fun directory ->
      let store = make_session directory "raw" ["user", "before compaction"; "assistant", "after compaction"] in
      let session = ok (store.read ~id:"raw") in
      let first_id = Option.get (List.hd session.Session.entries).Session.id in
      let second_id = Option.get (List.nth session.Session.entries 1).Session.id in
      ignore
        (ok
           (store.compact ~id:"raw" ~first_kept_entry_id:second_id
              ~summary:"compacted raw history"));
      let compacted = ok (store.read ~id:"raw") in
      let active_entries = ok (Session.context_entries compacted) in
      assert
        (not
           (List.exists
              (fun entry -> entry.Session.id = Some first_id) active_entries));
      assert
        (List.exists
           (fun entry -> entry.Session.id = Some second_id) active_entries);
      let by_offset =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (arguments ["id", string "raw"; "offset", int 0; "limit", int 1]))
      in
      assert (contains by_offset.Tool.stdout "before compaction");
      assert (contains by_offset.Tool.stdout "raw offset=0");
      let by_id =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (arguments ["id", string "raw"; "entry_id", string second_id]))
      in
      assert (contains by_id.Tool.stdout "after compaction");
      assert (contains by_id.Tool.stdout ("entry=" ^ second_id));
      assert (not (contains by_id.Tool.stdout "before compaction"));
      expect_error "cannot be combined"
        (Recall.execute_session_read ~session_dir:directory
           (arguments ["id", string "raw"; "entry_id", string second_id;
                       "offset", int 0]));
      expect_error "cannot be combined"
        (Recall.execute_session_read ~session_dir:directory
           (arguments ["id", string "raw"; "entry_id", string second_id;
                       "limit", int 1]));
      expect_error "entry_id must be a string"
        (Recall.execute_session_read ~session_dir:directory
           (arguments ["id", string "raw"; "entry_id", int 1]));
      expect_error "not found"
        (Recall.execute_session_read ~session_dir:directory
           (arguments ["id", string "raw"; "entry_id", string "missing"])))

let test_session_large_file_search_and_list () =
  with_temp_dir (fun directory ->
      let _ =
        make_session directory "huge"
          ["user", String.make (1024 * 1024 + 32) 'x' ^ " huge-file-needle"]
      in
      let listed = ok (Recall.execute_session_list ~session_dir:directory (arguments [])) in
      assert (contains listed.Tool.stdout "id=huge");
      assert (contains listed.Tool.stdout "entries=1");
      assert (not (contains listed.Tool.stdout "entries=?"));
      let found =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "huge-file-needle"]))
      in
      assert (contains found.Tool.stdout "session:huge entry=");
      assert (contains found.Tool.stdout "huge-file-needle");
      assert (not found.Tool.truncated))

let test_session_search_or_and_paging () =
  with_temp_dir (fun directory ->
      let _ =
        make_session directory "paging"
          ["user", "alpha alpha"; "assistant", "beta only";
           "user", "alpha beta beta"; "assistant", "unrelated"]
      in
      let page number =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "alpha beta"; "limit", int 1;
                         "page", int number]))
      in
      let first = page 1 in
      let second = page 2 in
      let third = page 3 in
      List.iter2
        (fun output number ->
          let header = Printf.sprintf "Total matches: 3\nPage %d\n" number in
          assert (String.starts_with ~prefix:header output.Tool.stdout))
        [first; second; third] [1; 2; 3];
      let result_label output =
        match
          List.filter
            (fun line ->
              String.starts_with ~prefix:"session:paging entry=" line)
            (String.split_on_char '\n' output.Tool.stdout)
        with
        | [label] -> label
        | _ -> failwith "expected one session result label"
      in
      let first_label = result_label first in
      let second_label = result_label second in
      let third_label = result_label third in
      assert (first_label <> second_label);
      assert (first_label <> third_label);
      assert (second_label <> third_label);
      assert (contains first.Tool.stdout "alpha beta beta");
      assert (contains second.Tool.stdout "alpha alpha");
      assert (contains third.Tool.stdout "beta only");
      let beyond = page 4 in
      assert (contains beyond.Tool.stdout "Total matches: 3");
      assert (contains beyond.Tool.stdout "Page 4");
      assert (contains beyond.Tool.stdout "available pages: 1..3");
      expect_error "positive integer"
        (Recall.execute_session_search ~session_dir:directory
           (arguments ["query", string "alpha"; "page", int 0]));
      expect_error "page must be an integer"
        (Recall.execute_session_search ~session_dir:directory
           (arguments ["query", string "alpha"; "page", string "one"])))

let test_session_search_incomplete_when_source_is_corrupt () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "valid" ["user", "safe"] in
      write (Filename.concat directory "broken.jsonl") "not json\n";
      let output =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "absent"]))
      in
      assert
        (output.Tool.stdout =
         "No matches in searched sources; search was incomplete; see diagnostics.\nTotal matches: 0\nPage 1\n");
      assert (contains output.Tool.stderr "broken");
      assert output.Tool.truncated)

let test_session_read_special_entry_rendering () =
  with_temp_dir (fun directory ->
      let store = make_session directory "special" ["user", "original text"] in
      let session = ok (store.read ~id:"special") in
      let target = Option.get (List.hd session.Session.entries).Session.id in
      ignore (ok (store.append_branch_summary ~id:"special" ~summary:"branch summary needle"));
      ignore
        (ok
           (store.append_custom_message ~id:"special"
              ~content:(string "custom message needle")));
      ignore
        (ok
           (store.append_context_edit ~id:"special" ~target_id:target
              ~replacement:(`Assoc ["content", string "edited message needle"])));
      let output =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (arguments ["id", string "special"]))
      in
      assert (contains output.Tool.stdout "branch summary needle");
      assert (contains output.Tool.stdout "custom message needle");
      assert (contains output.Tool.stdout "edited message needle");
      assert (contains output.Tool.stdout "original text");
      assert (contains output.Tool.stdout "kind=context_edit"))

let test_session_raw_tool_payloads_are_searchable () =
  with_temp_dir (fun directory ->
      let _ = make_session directory "tools" ["user", "start"] in
      ignore
        (ok
           (Store.append_tool_call_with_thinking_unlocked ~session_dir:directory
              ~id:"tools" ~text:"calling a tool"
              ~calls:["call-1", "lookup", `Assoc ["q", string "raw-tool-needle"]]
              ~thinking:(Some "hidden-thinking")));
      ignore
        (ok
           (Store.append_tool_result ~session_dir:directory ~id:"tools"
              ~tool_call_id:"call-1" ~tool_name:"lookup"
              ~text:"tool-result-needle" ~is_error:false));
      let output =
        ok
          (Recall.execute_session_read ~session_dir:directory
             (arguments ["id", string "tools"]))
      in
      assert (contains output.Tool.stdout "raw-tool-needle");
      assert (contains output.Tool.stdout "tool-result-needle");
      assert (not (contains output.Tool.stdout "hidden-thinking"));
      let found =
        ok
          (Recall.execute_session_search ~session_dir:directory
             (arguments ["query", string "raw-tool-needle tool-result-needle";
                         "limit", int 20]))
      in
      assert (contains found.Tool.stdout "raw-tool-needle");
      assert (contains found.Tool.stdout "tool-result-needle");
      assert (contains found.Tool.stdout "Total matches: 2"))

let call name fields = { Model.argument_error = None; Model.id = "call"; name; arguments = arguments fields }

let test_tool_dispatch_uses_memory_environment () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      Unix.putenv "BOILERPLATE_MEMORY" root;
      let output =
        ok
          (Boilerplate.Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_write"
                      ["target", string "note"; "path", string "dispatch.md";
                       "content", string "through tools"]))
      in
      assert (output.Tool.exit_code = 0);
      assert (read (Filename.concat root "notes/dispatch.md") = "through tools");
      let output =
        ok
          (Boilerplate.Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_read" ["target", string "note"; "path", string "dispatch.md"]))
      in
      assert (output.Tool.stdout = "through tools"))

let test_scratchpad_display () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      assert (ok (Memory_runtime.scratchpad_display ~root) = "Scratchpad is empty.");
      assert (Sys.is_directory root);
      assert (not (Sys.file_exists (Filename.concat root "SCRATCHPAD.md")));
      write (Filename.concat root "SCRATCHPAD.md")
        (String.concat "\n"
           ["# Queue";
            "- [ ] <!-- scratchpad:first --> write the spec";
            "- [X] <!-- scratchpad:second --> review the spec";
            "- [ ] <!-- scratchpad: --> invalid empty id";
            "- [ ] <!-- scratchpad:oops--> missing separator";
            "note <!-- scratchpad:not-an-item --> stays verbatim";
            ""]);
      assert
        (ok (Memory_runtime.scratchpad_display ~root) =
         String.concat "\n"
           ["# Queue";
            "- [ ] write the spec";
            "- [x] review the spec";
            "- [ ] <!-- scratchpad: --> invalid empty id";
            "- [ ] <!-- scratchpad:oops--> missing separator";
            "note <!-- scratchpad:not-an-item --> stays verbatim"]);
      assert
        (read (Filename.concat root "SCRATCHPAD.md") =
         String.concat "\n"
           ["# Queue";
            "- [ ] <!-- scratchpad:first --> write the spec";
            "- [X] <!-- scratchpad:second --> review the spec";
            "- [ ] <!-- scratchpad: --> invalid empty id";
            "- [ ] <!-- scratchpad:oops--> missing separator";
            "note <!-- scratchpad:not-an-item --> stays verbatim";
            ""]);
      write (Filename.concat root "SCRATCHPAD.md") "  raw note  \n\n";
      assert (ok (Memory_runtime.scratchpad_display ~root) = "  raw note  ");
      write (Filename.concat root "SCRATCHPAD.md") "\n\n";
      assert
        (ok (Memory_runtime.scratchpad_display ~root) = "Scratchpad is empty."))

let test_memory_subject_crud_and_list () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let path = Filename.concat root "subjects/topic.md" in
      let written =
        ok
          (memory_write root
             ["target", string "subject"; "path", string "topic.md";
              "content", string "# Topic\n\nbody"; "mode", string "overwrite"])
      in
      assert (contains written.Tool.stdout "subjects/topic.md");
      assert (written.Tool.stderr = "");
      assert (read path = "# Topic\n\nbody");
      let read_back =
        ok (memory_read root ["target", string "subject"; "path", string "topic.md"])
      in
      assert (read_back.Tool.stdout = "# Topic\n\nbody");
      let edited =
        ok
          (memory_edit root
             ["target", string "subject"; "path", string "topic.md";
              "oldText", string "body"; "newText", string "updated"])
      in
      assert (contains edited.Tool.stdout "subjects/topic.md");
      assert (read path = "# Topic\n\nupdated");
      ignore
        (ok
           (memory_forget root
              ["target", string "subject"; "path", string "topic.md";
               "oldText", string "updated"]));
      assert (read path = "# Topic\n\n");
      let listed = ok (memory_read root ["target", string "list"]) in
      assert (contains listed.Tool.stdout "Subjects");
      assert (contains listed.Tool.stdout "subjects/topic.md");
      ignore
        (ok
           (memory_delete root
              ["target", string "subject"; "path", string "topic.md";
               "confirm", bool true]));
      assert (not (Sys.file_exists path));
      expect_error "not found"
        (memory_read root ["target", string "subject"; "path", string "topic.md"]);
      expect_error "not found"
        (memory_edit root
           ["target", string "subject"; "path", string "topic.md";
            "oldText", string "x"; "newText", string "y"]);
      expect_error "not found"
        (memory_forget root
           ["target", string "subject"; "path", string "topic.md";
            "oldText", string "x"]);
      expect_error "not found"
        (memory_delete root
           ["target", string "subject"; "path", string "topic.md";
            "confirm", bool true]);
      assert (not (Sys.file_exists (Filename.concat root "notes/topic.md"))))

let test_memory_subject_rejects_unsafe_paths () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let outside = Filename.concat directory "outside" in
      make_dirs outside;
      let secret = Filename.concat outside "secret.md" in
      write secret "secret";
      make_dirs (Filename.concat root "subjects");
      Unix.symlink outside (Filename.concat root "subjects/escape");
      Unix.symlink secret (Filename.concat root "subjects/link.md");
      make_dirs (Filename.concat root "notes");
      let notes_secret = Filename.concat root "notes/secret.md" in
      let memory_file = Filename.concat root "MEMORY.md" in
      write notes_secret "notes secret";
      write memory_file "memory secret";
      Unix.symlink "../notes/secret.md" (Filename.concat root "subjects/in-root.md");
      Unix.symlink "../MEMORY.md" (Filename.concat root "subjects/memory-link.md");
      expect_error "relative"
        (memory_write root
           ["target", string "subject"; "path", string "/tmp/absolute.md";
            "content", string "bad"]);
      expect_error "traversal"
        (memory_write root
           ["target", string "subject"; "path", string "../outside.md";
            "content", string "bad"]);
      expect_error ".md"
        (memory_write root
           ["target", string "subject"; "path", string "topic.txt";
            "content", string "bad"]);
      expect_error "symbolic links"
        (memory_write root
           ["target", string "subject"; "path", string "escape/secret.md";
            "content", string "bad"]);
      expect_error "escapes"
        (memory_write root
           ["target", string "subject"; "path", string "link.md";
            "content", string "bad"]);
      expect_error "escapes"
        (memory_read root ["target", string "subject"; "path", string "link.md"]);
      assert (read secret = "secret");
      expect_error "escapes"
        (memory_read root ["target", string "subject"; "path", string "in-root.md"]);
      expect_error "escapes"
        (memory_write root
           ["target", string "subject"; "path", string "in-root.md";
            "content", string "bad"]);
      expect_error "escapes"
        (memory_edit root
           ["target", string "subject"; "path", string "in-root.md";
            "oldText", string "x"; "newText", string "y"]);
      expect_error "escapes"
        (memory_forget root
           ["target", string "subject"; "path", string "in-root.md";
            "oldText", string "x"]);
      expect_error "escapes"
        (memory_delete root
           ["target", string "subject"; "path", string "memory-link.md";
            "confirm", bool true]);
      assert (read notes_secret = "notes secret");
      assert (read memory_file = "memory secret");
      expect_error "relative"
        (memory_read root ["target", string "subject"; "path", string "/tmp/x.md"]);
      expect_error "traversal"
        (memory_read root ["target", string "subject"; "path", string "../outside.md"]);
      expect_error ".md"
        (memory_read root ["target", string "subject"; "path", string "topic.txt"]);
      expect_error "traversal"
        (memory_edit root
           ["target", string "subject"; "path", string "../outside.md";
            "oldText", string "x"; "newText", string "y"]);
      expect_error "traversal"
        (memory_forget root
           ["target", string "subject"; "path", string "../outside.md";
            "oldText", string "x"]);
      expect_error "traversal"
        (memory_delete root
           ["target", string "subject"; "path", string "../outside.md";
            "confirm", bool true]);
      expect_error "not found"
        (memory_edit root
           ["target", string "subject"; "path", string "missing.md";
            "oldText", string "x"; "newText", string "y"]);
      expect_error "not found"
        (memory_forget root
           ["target", string "subject"; "path", string "missing.md";
            "oldText", string "x"]);
      expect_error "not found"
        (memory_delete root
           ["target", string "subject"; "path", string "missing.md";
            "confirm", bool true]);
      let linked_root = Filename.concat directory "linked-memory" in
      make_dirs linked_root;
      Unix.symlink outside (Filename.concat linked_root "subjects");
      expect_error "symbolic links"
        (memory_write linked_root
           ["target", string "subject"; "path", string "topic.md";
            "content", string "bad"]);
      expect_error "symbolic links"
        (memory_read linked_root ["target", string "subject"; "path", string "topic.md"]);
      expect_error "symbolic links"
        (memory_edit linked_root
           ["target", string "subject"; "path", string "topic.md";
            "oldText", string "x"; "newText", string "y"]);
      expect_error "symbolic links"
        (memory_forget linked_root
           ["target", string "subject"; "path", string "topic.md";
            "oldText", string "x"]);
      expect_error "symbolic links"
        (memory_delete linked_root
           ["target", string "subject"; "path", string "topic.md";
            "confirm", bool true]);
      expect_error "symbolic links"
        (memory_read linked_root ["target", string "list"]);
      assert (not (Sys.file_exists (Filename.concat outside "topic.md"))))

let test_memory_subject_style_warnings () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let bad =
        ok
          (memory_write root
             ["target", string "subject"; "path", string "Bad_Name.md";
              "content", string "no title"; "mode", string "overwrite"])
      in
      assert (contains bad.Tool.stderr "warning");
      assert (contains bad.Tool.stderr "kebab-case");
      assert (contains bad.Tool.stderr "first line");
      let good =
        ok
          (memory_write root
             ["target", string "subject"; "path", string "good-name.md";
              "content", string "# Good\n"; "mode", string "overwrite"])
      in
      assert (good.Tool.stderr = "");
      let edited =
        ok
          (memory_edit root
             ["target", string "subject"; "path", string "Bad_Name.md";
              "oldText", string "no"; "newText", string "yes"])
      in
      assert (contains edited.Tool.stderr "warning"))

let test_hidden_unicode_memory_read_write_and_edit () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      let payload = "\xF3\xA0\x81\x8F" in
      let written =
        ok
          (memory_write root
             ["target", string "long_term";
              "content", string ("before" ^ payload ^ "after");
              "mode", string "overwrite"])
      in
      assert (read (Filename.concat root "MEMORY.md") = "beforeafter");
      assert (contains written.Tool.stderr "tag-block count=1 offsets=6");
      write (Filename.concat root "MEMORY.md") ("old" ^ payload ^ "new");
      let read_back = ok (memory_read root ["target", string "long_term"]) in
      assert (read_back.Tool.stdout = "oldnew");
      assert (contains read_back.Tool.stderr "tag-block count=1 offsets=3");
      let edited =
        ok
          (memory_edit root
             ["target", string "long_term"; "oldText", string "old";
              "newText", string "new"])
      in
      assert (read (Filename.concat root "MEMORY.md") = "newnew");
      assert (contains edited.Tool.stderr "tag-block count=1 offsets=3"))

let test_hidden_unicode_scratchpad_read_report () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      Unix.mkdir root 0o755;
      let payload = "\xF3\xA0\x81\x8F" in
      write (Filename.concat root "SCRATCHPAD.md")
        ("before" ^ payload ^ "after\n");
      let listed =
        ok
          (Memory_runtime.execute_scratchpad ~root
             (`Assoc ["action", string "list"]))
      in
      assert (contains listed.Tool.stdout "beforeafter");
      assert (contains listed.Tool.stderr "tag-block count=1 offsets=6"))

let () =
  test_hidden_unicode_memory_read_write_and_edit ();
  test_hidden_unicode_scratchpad_read_report ();
  test_scratchpad_display ();
  test_memory_read_write_append_overwrite ();
  test_memory_daily_note_file_and_list ();
  test_memory_read_relative_and_symlinked_roots ();
  test_memory_rejects_dangling_final_symlink ();
  test_memory_missing_root_and_utc_today ();
  test_memory_missing_root_first_use ();
  test_memory_missing_root_search_and_scratchpad ();
  test_memory_scratchpad_add_list_and_duplicate_text_ids ();
  test_memory_scratchpad_update_fields_and_position ();
  test_memory_scratchpad_remove_one_and_many ();
  test_memory_scratchpad_legacy_migration_and_unrelated_content ();
  test_memory_scratchpad_validation_and_removed_actions ();
  test_memory_scratchpad_missing_root ();
  test_memory_scratchpad_concurrent_processes ();
  test_memory_target_lock_serializes_writers ();
  test_memory_exact_change_lock_serializes_writers ();
  test_memory_scratchpad_stale_lock_requires_manual_removal ();
  test_memory_search_matching_and_bounds ();
  test_memory_search_diagnoses_escaping_symlink ();
  test_memory_search_follows_confined_symlink ();
  test_memory_rejects_path_for_fixed_targets ();
  test_memory_subject_crud_and_list ();
  test_memory_subject_rejects_unsafe_paths ();
  test_memory_subject_style_warnings ();
  test_memory_rejects_unsafe_paths_and_preserves_mode ();
  test_memory_read_and_write_bounds ();
  test_memory_search_skips_unreadable_file ();
  test_memory_edit_preserves_bytes_mode_and_bounds_output ();
  test_memory_edit_replace_all_and_empty_new_text ();
  test_memory_edit_rejects_invalid_matches_without_change ();
  test_memory_forget_removes_text_and_updates_read_search ();
  test_memory_delete_requires_confirmation_and_preserves_other_entries ();
  test_memory_delete_strips_hidden_path ();
  test_memory_delete_error_reports_hidden_path ();
  test_memory_mutations_reject_unsafe_paths ();
  test_session_list_search_and_read ();
  test_session_read_output_bound ();
  test_session_read_tail_selects_last_message ();
  test_session_search_file_bound ();
  test_session_search_skips_unreadable_artifact ();
  test_session_search_nested_bounds_skip_later_workspaces ();
  test_session_search_no_matches_and_bounds ();
  test_session_search_zero_matches_beyond_page_one ();
  test_session_search_candidate_cap_keeps_high_scores ();
  test_session_search_snippet_preserves_utf8 ();
  test_session_read_raw_entries_before_compaction ();
  test_session_large_file_search_and_list ();
  test_session_search_or_and_paging ();
  test_session_search_incomplete_when_source_is_corrupt ();
  test_session_read_special_entry_rendering ();
  test_session_raw_tool_payloads_are_searchable ();
  test_tool_dispatch_uses_memory_environment ();
  print_endline "test_memory_recall: ok"
