module Memory_runtime = Ocaml_agent.Memory_runtime
module Recall = Ocaml_agent.Recall
module Store = Ocaml_agent.Store
module Session = Ocaml_agent.Session
module Model = Ocaml_agent.Model
module Tool = Ocaml_agent.Tool

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-memory-recall" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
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

let memory_read root fields = Memory_runtime.execute_read ~root (arguments fields)
let memory_write root fields = Memory_runtime.execute_write ~root (arguments fields)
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
      expect_error "No such file" (memory_read root ["target", string "list"]);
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

let test_memory_scratchpad_uppercase_undo () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs root;
      let path = Filename.concat root "SCRATCHPAD.md" in
      write path "- [X] upper task\n";
      ignore (ok (scratchpad root ["action", string "undo"; "text", string "upper"]));
      assert (read path = "- [ ] upper task\n"))

let test_memory_scratchpad_clear_done_empty () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      make_dirs root;
      let path = Filename.concat root "SCRATCHPAD.md" in
      write path "";
      let output = ok (scratchpad root ["action", string "clear_done"]) in
      assert (output.Tool.stdout = "Scratchpad is empty.\n");
      assert (read path = "");
      let missing_root = Filename.concat directory "new-root" in
      let missing_output =
        ok (scratchpad missing_root ["action", string "clear_done"])
      in
      assert (missing_output.Tool.stdout = "Scratchpad is empty.\n");
      assert (not (Sys.file_exists (Filename.concat missing_root "SCRATCHPAD.md"))))

let test_memory_scratchpad_actions () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      ignore (ok (scratchpad root ["action", string "add"; "text", string "first task"]));
      ignore (ok (scratchpad root ["action", string "add"; "text", string "second task"]));
      let path = Filename.concat root "SCRATCHPAD.md" in
      assert (read path = "- [ ] first task\n- [ ] second task\n");
      let listed = ok (scratchpad root ["action", string "list"]) in
      assert (contains listed.Tool.stdout "first task");
      ignore (ok (scratchpad root ["action", string "done"; "text", string "first"]));
      assert (contains (read path) "- [x] first task");
      ignore (ok (scratchpad root ["action", string "undo"; "text", string "first"]));
      assert (contains (read path) "- [ ] first task");
      ignore (ok (scratchpad root ["action", string "done"; "text", string "first"]));
      ignore (ok (scratchpad root ["action", string "clear_done"]));
      assert (read path = "- [ ] second task\n");
      expect_error "no matching" (scratchpad root ["action", string "done"; "text", string "absent"]);
      expect_error "one line"
        (scratchpad root ["action", string "add"; "text", string "bad\nline"]))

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
      assert (contains found.Tool.stdout "session:alpha:2");
      assert (contains found.Tool.stdout "workspace:alpha/note.txt:1");
      assert (contains found.Tool.stdout "workspace:sub-1/deep/artifact.md:1");
      assert (contains found.Tool.stderr "skipped session broken");
      assert (not (contains found.Tool.stdout "hidden"));
      assert (not (contains found.Tool.stdout "binary.dat"));
      let one =
        ok (Recall.execute_session_read ~session_dir:directory
              (arguments ["id", string "alpha"; "offset", int 1; "limit", int 1]))
      in
      assert (contains one.Tool.stdout "## 1 assistant");
      assert (not (contains one.Tool.stdout "## 0 user"));
      let beyond =
        ok (Recall.execute_session_read ~session_dir:directory
              (arguments ["id", string "alpha"; "offset", int 99]))
      in
      assert (contains beyond.Tool.stdout "No messages.");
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
      assert (none.Tool.stdout = "No matches found.\n");
      expect_error "between 1 and 20"
        (Recall.execute_session_search ~session_dir:directory
           (arguments ["query", string "one"; "limit", int 21])))

let call name fields = { Model.id = "call"; name; arguments = arguments fields }

let test_tool_dispatch_uses_memory_environment () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "memory" in
      Unix.putenv "OCAML_AGENT_MEMORY" root;
      let output =
        ok
          (Ocaml_agent.Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_write"
                      ["target", string "note"; "path", string "dispatch.md";
                       "content", string "through tools"]))
      in
      assert (output.Tool.exit_code = 0);
      assert (read (Filename.concat root "notes/dispatch.md") = "through tools");
      let output =
        ok
          (Ocaml_agent.Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_read" ["target", string "note"; "path", string "dispatch.md"]))
      in
      assert (output.Tool.stdout = "through tools"))

let () =
  test_memory_read_write_append_overwrite ();
  test_memory_daily_note_file_and_list ();
  test_memory_read_relative_and_symlinked_roots ();
  test_memory_rejects_dangling_final_symlink ();
  test_memory_missing_root_and_utc_today ();
  test_memory_scratchpad_uppercase_undo ();
  test_memory_scratchpad_clear_done_empty ();
  test_memory_scratchpad_actions ();
  test_memory_search_matching_and_bounds ();
  test_memory_rejects_unsafe_paths_and_preserves_mode ();
  test_memory_read_and_write_bounds ();
  test_memory_search_skips_unreadable_file ();
  test_session_list_search_and_read ();
  test_session_read_output_bound ();
  test_session_search_file_bound ();
  test_session_search_skips_unreadable_artifact ();
  test_session_search_nested_bounds_skip_later_workspaces ();
  test_session_search_no_matches_and_bounds ();
  test_tool_dispatch_uses_memory_environment ();
  print_endline "test_memory_recall: ok"
