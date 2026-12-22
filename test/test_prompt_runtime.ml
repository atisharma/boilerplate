module Prompt_runtime = Ocaml_agent.Prompt_runtime

let prompt_env =
  [ "OCAML_AGENT_SYSTEM_PROMPT_FILE";
    "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE"; "OCAML_AGENT_CONTEXT_DIR";
    "OCAML_AGENT_SKILLS" ]

let clear_env () = List.iter (fun name -> Unix.putenv name "") prompt_env

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-prompt-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel text)

let expect_error fragment f =
  match f () with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected error containing: " ^ fragment)

let test_base_prompt () =
  clear_env ();
  let prompt = ok (Prompt_runtime.load ()) in
  assert (prompt = Prompt_runtime.base_prompt);
  assert (contains prompt "ocaml-agent");
  assert (contains prompt "workspace");
  assert (contains prompt "truthful");
  assert (not (contains prompt "/pi"))

let test_replacement_file_precedes_base () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "system.md" in
      write path "replacement instructions";
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" path;
      assert (ok (Prompt_runtime.load ()) = "replacement instructions"))

let test_append_file_follows_blank_line () =
  with_temp_dir (fun directory ->
      clear_env ();
      let replacement = Filename.concat directory "system.md" in
      let append = Filename.concat directory "append.md" in
      write replacement "replacement";
      write append "additional instructions";
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" replacement;
      Unix.putenv "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE" append;
      assert
        (ok (Prompt_runtime.load ())
        = "replacement\n\nadditional instructions"))

let test_context_files_are_sorted_formatted_and_skipped () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      write (Filename.concat context "02-second.md") "second";
      write (Filename.concat context "01-first.txt") " \nfirst\n ";
      write (Filename.concat context "10-tenth.md") "tenth\n";
      write (Filename.concat context ".hidden.md") "hidden";
      write (Filename.concat context "empty.md") "";
      write (Filename.concat context "whitespace.txt") " \n\t";
      Unix.mkdir (Filename.concat context "nested") 0o755;
      write (Filename.concat context "nested/ignored.md") "ignored";
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" context;
      let expected =
        Prompt_runtime.base_prompt
        ^ "\n\n## Early context\n\n"
        ^ "## 01-first.txt\n\nfirst\n\n"
        ^ "## 02-second.md\n\nsecond\n\n"
        ^ "## 10-tenth.md\n\ntenth"
      in
      assert (ok (Prompt_runtime.load ()) = expected);
      assert (ok (Prompt_runtime.load ()) = expected))

let test_context_uses_lexical_filename_order () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      write (Filename.concat context "2.md") "two";
      write (Filename.concat context "10.md") "ten";
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" context;
      let expected =
        Prompt_runtime.base_prompt
        ^ "\n\n## Early context\n\n## 10.md\n\nten\n\n## 2.md\n\ntwo"
      in
      assert (ok (Prompt_runtime.load ()) = expected))

let test_context_skips_symlinks () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      let target = Filename.concat directory "outside.md" in
      write target "outside content";
      write (Filename.concat context "real.md") "real content";
      Unix.symlink target (Filename.concat context "link.md");
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" context;
      let expected =
        Prompt_runtime.base_prompt
        ^ "\n\n## Early context\n\n## real.md\n\nreal content"
      in
      assert (ok (Prompt_runtime.load ()) = expected))

let test_context_rejects_newline_filenames () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      write (Filename.concat context "bad\nname.md") "content";
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" context;
      expect_error "contains a newline" Prompt_runtime.load)

let test_context_without_content_omits_section () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      write (Filename.concat context "empty.md") "";
      write (Filename.concat context ".hidden.md") "hidden";
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" context;
      assert (ok (Prompt_runtime.load ()) = Prompt_runtime.base_prompt))

let test_missing_replacement_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "missing.md" in
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" path;
      expect_error "missing.md" Prompt_runtime.load)

let test_missing_append_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "missing-append.md" in
      Unix.putenv "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE" path;
      expect_error "missing-append.md" Prompt_runtime.load)

let test_missing_context_directory_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "missing-context" in
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" path;
      expect_error "missing-context" Prompt_runtime.load)

let test_empty_replacement_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "empty.md" in
      write path " \n\t";
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" path;
      expect_error "empty or whitespace-only" Prompt_runtime.load)

let test_empty_append_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "empty-append.md" in
      write path "";
      Unix.putenv "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE" path;
      expect_error "empty or whitespace-only" Prompt_runtime.load)

let test_replacement_read_is_bounded () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "large.md" in
      write path (String.make (Prompt_runtime.max_file_bytes + 1) 'x');
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" path;
      expect_error "exceeds" Prompt_runtime.load)

let test_append_read_is_bounded () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "large-append.md" in
      write path (String.make (Prompt_runtime.max_file_bytes + 1) 'x');
      Unix.putenv "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE" path;
      expect_error "exceeds" Prompt_runtime.load)

let test_non_regular_replacement_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "prompt-directory" in
      Unix.mkdir path 0o755;
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" path;
      expect_error "not a regular file" Prompt_runtime.load)

let test_context_read_is_bounded () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      let path = Filename.concat context "large.md" in
      write path (String.make (Prompt_runtime.max_file_bytes + 1) 'x');
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" context;
      expect_error "exceeds" Prompt_runtime.load)

let test_skill_catalogue_is_appended_without_diagnostics () =
  with_temp_dir (fun directory ->
      clear_env ();
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      let demo = Filename.concat root "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      let invalid = Filename.concat root "Invalid" in
      Unix.mkdir invalid 0o755;
      write (Filename.concat invalid "SKILL.md")
        "---\nname: Invalid\ndescription: Invalid skill\n---\n";
      Unix.putenv "OCAML_AGENT_SKILLS" root;
      let prompt = ok (Prompt_runtime.load ()) in
      assert (contains prompt "## Skills");
      assert (contains prompt "- demo: Demo skill");
      assert (not (contains prompt "Invalid"));
      assert (not (contains prompt "Diagnostics:")))

let test_missing_implicit_skill_root_is_ignored () =
  with_temp_dir (fun directory ->
      clear_env ();
      let previous = Sys.getcwd () in
      Fun.protect
        ~finally:(fun () -> Unix.chdir previous)
        (fun () ->
          Unix.chdir directory;
          assert (ok (Prompt_runtime.load ()) = Prompt_runtime.base_prompt)))

let test_explicit_missing_skill_root_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let missing = Filename.concat directory "missing-skills" in
      Unix.putenv "OCAML_AGENT_SKILLS" missing;
      expect_error "cannot read skills root" Prompt_runtime.load)

let test_detailed_empty_skill_catalogue_omits_source () =
  with_temp_dir (fun directory ->
      clear_env ();
      let skills = Filename.concat directory "empty-skills" in
      Unix.mkdir skills 0o755;
      Unix.putenv "OCAML_AGENT_SKILLS" skills;
      let loaded = ok (Prompt_runtime.load_detailed ()) in
      assert (loaded.prompt = Prompt_runtime.base_prompt);
      assert (List.map (fun source -> source.Prompt_runtime.kind) loaded.sources =
                ["embedded"]))

let test_detailed_embedded_source () =
  clear_env ();
  let loaded = ok (Prompt_runtime.load_detailed ()) in
  assert (loaded.prompt = Prompt_runtime.base_prompt);
  assert (Prompt_runtime.source_summary loaded.sources = "embedded");
  assert (List.map (fun source -> source.Prompt_runtime.kind) loaded.sources =
            ["embedded"])

let test_detailed_multiple_sources () =
  with_temp_dir (fun directory ->
      clear_env ();
      let replacement = Filename.concat directory "system.md" in
      let append = Filename.concat directory "append.md" in
      let context = Filename.concat directory "context" in
      let skills = Filename.concat directory "skills" in
      let demo = Filename.concat skills "demo" in
      Unix.mkdir context 0o755;
      Unix.mkdir skills 0o755;
      Unix.mkdir demo 0o755;
      write replacement "replacement instructions";
      write append "append instructions";
      write (Filename.concat context "early.md") "early context";
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      Unix.putenv "OCAML_AGENT_SYSTEM_PROMPT_FILE" replacement;
      Unix.putenv "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE" append;
      Unix.putenv "OCAML_AGENT_CONTEXT_DIR" context;
      Unix.putenv "OCAML_AGENT_SKILLS" skills;
      let loaded = ok (Prompt_runtime.load_detailed ()) in
      let summary = Prompt_runtime.source_summary loaded.sources in
      assert (contains summary ("replacement=" ^ replacement));
      assert (contains summary ("append=" ^ append));
      assert (contains summary ("context=" ^ Filename.concat context "early.md"));
      assert (contains summary ("skills=" ^ skills));
      assert (not (contains summary "replacement instructions"));
      assert (not (contains summary "early context"));
      assert (List.map (fun source -> source.Prompt_runtime.kind) loaded.sources =
                ["replacement"; "append"; "context"; "skills"]))

let () =
  Test_support.run_tests
    [ test_base_prompt;
      test_detailed_empty_skill_catalogue_omits_source;
      test_detailed_embedded_source;
      test_detailed_multiple_sources;
      test_replacement_file_precedes_base;
      test_append_file_follows_blank_line;
      test_context_files_are_sorted_formatted_and_skipped;
      test_context_uses_lexical_filename_order;
      test_context_skips_symlinks;
      test_context_rejects_newline_filenames;
      test_context_without_content_omits_section;
      test_missing_replacement_file_is_an_error;
      test_missing_append_file_is_an_error;
      test_missing_context_directory_is_an_error;
      test_empty_replacement_file_is_an_error;
      test_empty_append_file_is_an_error;
      test_replacement_read_is_bounded;
      test_append_read_is_bounded;
      test_non_regular_replacement_is_an_error;
      test_context_read_is_bounded;
      test_skill_catalogue_is_appended_without_diagnostics;
      test_missing_implicit_skill_root_is_ignored;
      test_explicit_missing_skill_root_is_an_error ];
  print_endline "test_prompt_runtime: ok"
