module Docs = Boilerplate.Docs
module Prompt_runtime = Boilerplate.Prompt_runtime

let prompt_env =
  [ "BOILERPLATE_SYSTEM_PROMPT_FILE";
    "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE"; "BOILERPLATE_CONTEXT_DIR";
    "BOILERPLATE_DOCS_DIR"; "BOILERPLATE_SKILLS";
    "BOILERPLATE_SANDBOX_NETWORK"; "BOILERPLATE_SANDBOX_SECRETS_MOUNTS";
    "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS";
    "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS";
    "BOILERPLATE_SANDBOX_PATH_PREPEND";
    "BOILERPLATE_PROJECT_DIR"; "BOILERPLATE_PROJECT_READ_ONLY";
    "BOILERPLATE_RERANK_URL";
    "BOILERPLATE_RERANK_MODEL"; "BOILERPLATE_RERANK_API_KEY";
    "BOILERPLATE_RERANK_FORMAT"; "BOILERPLATE_RERANK_TIMEOUT" ]

let clear_env () = List.iter (fun name -> Unix.putenv name "") prompt_env

let default_environment =
  "## Environment\n\n"
  ^ "- Network: off; off (isolated namespace loopback only; no external network); credentials granted: false\n"
  ^ "- Mounts: /workspace (RW/read-write, kind=workspace, source=workspace)\n"
  ^ "- Reranker: disabled; format=auto; timeout=30s; api key configured=false\n"

let with_environment prompt = prompt ^ "\n\n" ^ default_environment
let base_with_environment = with_environment Prompt_runtime.base_prompt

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
  let path = Filename.temp_file "boilerplate-prompt-test" "" in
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
  assert (prompt = base_with_environment);
  assert (contains prompt "boilerplate");
  assert (contains prompt "/workspace");
  assert
    (contains prompt
       "with host-environment isolation and the configured network policy");
  assert (not (contains prompt "with network and host-environment isolation"));
  assert (contains prompt "skill_read");
  assert (contains prompt "memory tools");
  assert (contains prompt "truthful");
  assert (contains prompt "Do not claim a task is complete without verification");
  assert (contains prompt "Be concise");
  assert (String.ends_with ~suffix:"api key configured=false\n" prompt);
  assert (not (contains prompt "/pi"))

let test_docs_pointer_and_source () =
  with_temp_dir (fun directory ->
      clear_env ();
      let docs = Filename.concat directory "docs" in
      Unix.mkdir docs 0o755;
      write (Filename.concat docs "index.md") "# Docs\n";
      Unix.putenv "BOILERPLATE_DOCS_DIR" docs;
      let loaded = ok (Prompt_runtime.load_detailed ()) in
      assert (contains loaded.prompt "## Documentation");
      assert (contains loaded.prompt ".boilerplate-docs/index.md");
      let summary = Prompt_runtime.source_summary loaded.sources in
      assert (contains summary ("docs=" ^ docs));
      assert
        (List.map (fun source -> source.Prompt_runtime.kind) loaded.sources
        = [ "embedded"; "docs" ]);
      let replacement = Filename.concat directory "system.md" in
      write replacement "replacement";
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" replacement;
      let prompt = ok (Prompt_runtime.load ()) in
      assert (String.starts_with ~prefix:"replacement\n\n## Documentation" prompt))

let test_relative_prompt_path_uses_process_cwd () =
  with_temp_dir (fun directory ->
      clear_env ();
      let previous = Sys.getcwd () in
      Fun.protect
        ~finally:(fun () -> Unix.chdir previous)
        (fun () ->
          Unix.chdir directory;
          let prompts = Filename.concat directory "prompts" in
          Unix.mkdir prompts 0o755;
          write (Filename.concat prompts "system.md") "relative prompt";
          Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" "./prompts/system.md";
          let loaded = ok (Prompt_runtime.load_detailed ()) in
          assert (String.starts_with ~prefix:"relative prompt" loaded.prompt);
          assert
            (List.exists
               (fun source ->
                 source.Prompt_runtime.kind = "replacement"
                 && source.path = Some "./prompts/system.md")
               loaded.sources)))

let test_explicit_docs_errors () =
  with_temp_dir (fun directory ->
      clear_env ();
      let missing = Filename.concat directory "missing-docs" in
      Unix.putenv "BOILERPLATE_DOCS_DIR" missing;
      expect_error "missing-docs" Prompt_runtime.load;
      let empty = Filename.concat directory "empty-docs" in
      Unix.mkdir empty 0o755;
      Unix.putenv "BOILERPLATE_DOCS_DIR" empty;
      expect_error "missing index.md" Prompt_runtime.load;
      Unix.putenv "BOILERPLATE_DOCS_DIR" "/";
      (match Docs.resolve () with
       | Ok (Some "/") -> ()
       | Error error -> assert (contains error "missing index.md")
       | Ok _ -> failwith "filesystem root resolved to a different docs directory");
      let unreadable = Filename.concat directory "unreadable-docs" in
      Unix.mkdir unreadable 0o755;
      let index = Filename.concat unreadable "index.md" in
      write index "# Docs\n";
      Unix.chmod index 0o000;
      Unix.putenv "BOILERPLATE_DOCS_DIR" unreadable;
      expect_error "unreadable-docs" Prompt_runtime.load;
      Unix.chmod index 0o644)

let copy_file source destination =
  let source_channel = open_in_bin source in
  Fun.protect
    ~finally:(fun () -> close_in source_channel)
    (fun () ->
      let destination_channel = open_out_bin destination in
      Fun.protect
        ~finally:(fun () -> close_out destination_channel)
        (fun () ->
          let buffer = Bytes.create 65536 in
          let rec loop () =
            let count = input source_channel buffer 0 (Bytes.length buffer) in
            if count > 0 then (
              output destination_channel buffer 0 count;
              loop ())
          in
          loop ()))

let environment_with overrides =
  let names = List.map fst overrides in
  let inherited =
    Array.to_list (Unix.environment ())
    |> List.filter (fun entry ->
           not
             (List.exists
                (fun name -> String.starts_with ~prefix:(name ^ "=") entry)
                names))
  in
  Array.of_list
    (inherited @ List.map (fun (name, value) -> name ^ "=" ^ value) overrides)

let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let test_base_prompt_contract () =
  let text = Prompt_runtime.base_prompt in
  List.iter
    (fun fragment -> assert (contains text fragment))
    ["boilerplate"; "/workspace";
     "non-interactive bash";
     "with host-environment isolation and the configured network policy";
     "skill_read"; "memory tools"; "daily/YYYY-MM-DD.md";
     "target=\"daily\""; "truthful";
     "Do not claim a task is complete without verification"; "Be concise";
     "Read before editing"; "smallest coherent change";
     "After two failed attempts"; "subagents";
     "leading and trailing"; "`$...$` and display math";
     "not rendered as math"; "Steering"; "course corrections";
     "stop or cancel"];
  assert (not (contains text "do not restate prior reasoning"));
  assert (String.length text <= 3500);
  assert (List.length (String.split_on_char '\n' text) <= 70)


let test_default_docs_from_path_executable () =
  with_temp_dir (fun directory ->
      clear_env ();
      let bin = Filename.concat directory "bin" in
      let docs = Filename.concat bin "docs" in
      let cwd = Filename.concat directory "cwd" in
      let decoy = Filename.concat cwd "docs" in
      List.iter (fun path -> Unix.mkdir path 0o755) [bin; docs; cwd; decoy];
      let executable = Filename.concat bin "boilerplate" in
      copy_file (Unix.realpath Sys.executable_name) executable;
      Unix.chmod executable 0o755;
      write (Filename.concat docs "index.md") "# Installed docs\n";
      write (Filename.concat decoy "index.md") "# Wrong docs\n";
      let output = Filename.concat directory "probe.out" in
      let fd =
        Unix.openfile output [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o600
      in
      let env =
        environment_with
          [ ("PATH", bin ^ ":/usr/bin:/bin"); ("BOILERPLATE_DOCS_DIR", "") ]
      in
      let pid =
        Unix.create_process_env "/bin/sh"
          [| "/bin/sh"; "-c";
             "cd \"$1\" && exec boilerplate --docs-probe"; "sh"; cwd |]
          env Unix.stdin fd fd
      in
      Unix.close fd;
      let _, status = Unix.waitpid [] pid in
      assert (status = Unix.WEXITED 0);
      let expected = Unix.realpath docs in
      assert (String.trim (read_file output) = expected))

let test_replacement_file_precedes_base () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "system.md" in
      write path "replacement instructions";
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" path;
      assert
        (ok (Prompt_runtime.load ())
        = with_environment "replacement instructions"))

let test_append_file_follows_blank_line () =
  with_temp_dir (fun directory ->
      clear_env ();
      let replacement = Filename.concat directory "system.md" in
      let append = Filename.concat directory "append.md" in
      write replacement "replacement";
      write append "additional instructions";
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" replacement;
      Unix.putenv "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE" append;
      assert
        (ok (Prompt_runtime.load ())
        = with_environment "replacement\n\nadditional instructions"))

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
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" context;
      let expected =
        Prompt_runtime.base_prompt
        ^ "\n\n## Early context\n\n"
        ^ "## 01-first.txt\n\nfirst\n\n"
        ^ "## 02-second.md\n\nsecond\n\n"
        ^ "## 10-tenth.md\n\ntenth"
        ^ "\n\n" ^ default_environment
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
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" context;
      let expected =
        Prompt_runtime.base_prompt
        ^ "\n\n## Early context\n\n## 10.md\n\nten\n\n## 2.md\n\ntwo"
        ^ "\n\n" ^ default_environment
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
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" context;
      let expected =
        Prompt_runtime.base_prompt
        ^ "\n\n## Early context\n\n## real.md\n\nreal content"
        ^ "\n\n" ^ default_environment
      in
      assert (ok (Prompt_runtime.load ()) = expected))

let test_context_rejects_newline_filenames () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      write (Filename.concat context "bad\nname.md") "content";
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" context;
      expect_error "contains a newline" Prompt_runtime.load)

let test_context_without_content_omits_section () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      write (Filename.concat context "empty.md") "";
      write (Filename.concat context ".hidden.md") "hidden";
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" context;
      assert (ok (Prompt_runtime.load ()) = base_with_environment))

let test_missing_replacement_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "missing.md" in
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" path;
      expect_error "missing.md" Prompt_runtime.load)

let test_missing_append_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "missing-append.md" in
      Unix.putenv "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE" path;
      expect_error "missing-append.md" Prompt_runtime.load)

let test_missing_context_directory_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "missing-context" in
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" path;
      expect_error "missing-context" Prompt_runtime.load)

let test_empty_replacement_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "empty.md" in
      write path " \n\t";
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" path;
      expect_error "empty or whitespace-only" Prompt_runtime.load)

let test_empty_append_file_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "empty-append.md" in
      write path "";
      Unix.putenv "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE" path;
      expect_error "empty or whitespace-only" Prompt_runtime.load)

let test_replacement_read_is_bounded () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "large.md" in
      write path (String.make (Prompt_runtime.max_file_bytes + 1) 'x');
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" path;
      expect_error "exceeds" Prompt_runtime.load)

let test_append_read_is_bounded () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "large-append.md" in
      write path (String.make (Prompt_runtime.max_file_bytes + 1) 'x');
      Unix.putenv "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE" path;
      expect_error "exceeds" Prompt_runtime.load)

let test_non_regular_replacement_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let path = Filename.concat directory "prompt-directory" in
      Unix.mkdir path 0o755;
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" path;
      expect_error "not a regular file" Prompt_runtime.load)

let test_context_read_is_bounded () =
  with_temp_dir (fun directory ->
      clear_env ();
      let context = Filename.concat directory "context" in
      Unix.mkdir context 0o755;
      let path = Filename.concat context "large.md" in
      write path (String.make (Prompt_runtime.max_file_bytes + 1) 'x');
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" context;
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
      Unix.putenv "BOILERPLATE_SKILLS" root;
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
          assert (ok (Prompt_runtime.load ()) = base_with_environment)))

let test_explicit_missing_skill_root_is_an_error () =
  with_temp_dir (fun directory ->
      clear_env ();
      let missing = Filename.concat directory "missing-skills" in
      Unix.putenv "BOILERPLATE_SKILLS" missing;
      expect_error "cannot read skills root" Prompt_runtime.load)

let test_detailed_empty_skill_catalogue_omits_source () =
  with_temp_dir (fun directory ->
      clear_env ();
      let skills = Filename.concat directory "empty-skills" in
      Unix.mkdir skills 0o755;
      Unix.putenv "BOILERPLATE_SKILLS" skills;
      let loaded = ok (Prompt_runtime.load_detailed ()) in
      assert (loaded.prompt = base_with_environment);
      assert (List.map (fun source -> source.Prompt_runtime.kind) loaded.sources =
                ["embedded"]))

let test_detailed_embedded_source () =
  clear_env ();
  let loaded = ok (Prompt_runtime.load_detailed ()) in
  assert (loaded.prompt = base_with_environment);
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
      Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" replacement;
      Unix.putenv "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE" append;
      Unix.putenv "BOILERPLATE_CONTEXT_DIR" context;
      Unix.putenv "BOILERPLATE_SKILLS" skills;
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

let test_environment_mounts_and_secrets_warning () =
  clear_env ();
  let read_only = Test_support.project_file "README.md" in
  let read_write = Test_support.project_file "LICENSE" in
  let secrets = Test_support.project_file "dune-project" in
  let json paths =
    Yojson.Basic.to_string (`List (List.map (fun path -> `String path) paths))
  in
  Unix.putenv "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" (json [read_only]);
  Unix.putenv "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" (json [read_write]);
  Unix.putenv "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" (json [secrets]);
  Unix.putenv "BOILERPLATE_SANDBOX_NETWORK" "lan";
  let prompt = ok (Prompt_runtime.load ()) in
  assert
    (contains prompt
       "/workspace (RW/read-write, kind=workspace, source=workspace)");
  assert
    (contains prompt
       (Unix.realpath read_only
       ^ " (RO/read-only, kind=configured, source=configured)"));
  assert
    (contains prompt
       (Unix.realpath read_write
       ^ " (RW/read-write, kind=configured, source=configured)"));
  assert
    (contains prompt
       (Unix.realpath secrets
       ^ " (RO/read-only, kind=secrets, source=secrets)"));
  assert (contains prompt "Warning: secrets mounts are active");
  assert (contains prompt "credentials granted: false")

let test_environment_reranker_status_redacts_key () =
  clear_env ();
  Unix.putenv "BOILERPLATE_RERANK_URL" "http://127.0.0.1:9/rerank";
  Unix.putenv "BOILERPLATE_RERANK_MODEL" "local-reranker";
  Unix.putenv "BOILERPLATE_RERANK_API_KEY" "secret-key";
  Unix.putenv "BOILERPLATE_RERANK_FORMAT" "auto";
  Unix.putenv "BOILERPLATE_RERANK_TIMEOUT" "5";
  let prompt = ok (Prompt_runtime.load ()) in
  assert (contains prompt "Reranker: valid; format=cohere; timeout=5s");
  assert (contains prompt "api key configured=true");
  assert (not (contains prompt "secret-key"))

let test_environment_mount_error_is_visible_not_fatal () =
  clear_env ();
  Unix.putenv "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS"
    "[\"/definitely/missing/boilerplate-mount\"]";
  let prompt = ok (Prompt_runtime.load ()) in
  assert (contains prompt "Runtime error:");
  assert (contains prompt "boilerplate-mount")

let () =
  if Array.length Sys.argv = 2 && Sys.argv.(1) = "--docs-probe" then
    match Docs.resolve () with
    | Ok (Some path) -> print_endline path
    | Ok None -> print_endline "none"
    | Error error ->
      prerr_endline error;
      exit 1
  else (
    Test_support.run_tests
      [ test_base_prompt; test_base_prompt_contract;
      test_docs_pointer_and_source;
      test_relative_prompt_path_uses_process_cwd;
      test_explicit_docs_errors;
      test_default_docs_from_path_executable;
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
      test_explicit_missing_skill_root_is_an_error;
      test_environment_mounts_and_secrets_warning;
      test_environment_reranker_status_redacts_key;
      test_environment_mount_error_is_visible_not_fatal ];
    print_endline "test_prompt_runtime: ok")
