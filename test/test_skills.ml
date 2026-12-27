module Skills = Boilerplate.Skills

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-skills" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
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

let expect_error fragment result =
  match result with
  | Error error ->
    if not (contains error fragment) then
      failwith (Printf.sprintf "expected error containing %S, got %S" fragment error)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let with_env name value f =
  let previous = Sys.getenv_opt name in
  (match value with
   | Some value -> Unix.putenv name value
   | None -> Unix.putenv name "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    (fun () -> f ())

let make_skill root name frontmatter body =
  let directory = Filename.concat root name in
  Unix.mkdir directory 0o755;
  write (Filename.concat directory "SKILL.md") (frontmatter ^ body)

let simple name description =
  Printf.sprintf "---\nname: %s\ndescription: %s\n---\n\nInstructions for %s.\n"
    name description name

let test_direct_discovery_and_catalogue () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "alpha" (simple "alpha" "Alpha instructions") "";
      make_skill root "beta"
        "---\nname: beta\ndescription: >-\n  First part\n  second part\n---\nBeta body.\n" "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries =
                ["alpha"; "beta"]);
      assert ((List.nth catalogue.Skills.entries 1).Skills.description =
                "First part second part");
      assert (catalogue.Skills.diagnostics = []);
      let section =
        ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.catalogue_section)
      in
      assert (section =
                "## Skills\n- alpha: Alpha instructions\n- beta: First part second part\n");
      let text =
        ok (with_env "BOILERPLATE_SKILLS" (Some root)
              (fun () -> Skills.read ~name:"alpha" ()))
      in
      assert (contains text "Instructions for alpha.");
      assert (contains text "description: Alpha instructions"))

let test_shared_tree_symlink () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      let shared = Filename.concat directory "shared" in
      Unix.mkdir root 0o755;
      Unix.mkdir shared 0o755;
      make_skill shared "demo" (simple "demo" "Shared skill") "";
      let target = Filename.concat shared "demo" in
      write (Filename.concat target "reference.txt") "shared reference";
      Unix.symlink target (Filename.concat root "demo");
      let catalogue =
        ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list)
      in
      assert (List.length catalogue.Skills.entries = 1);
      assert ((List.hd catalogue.Skills.entries).Skills.directory = Unix.realpath target);
      let text =
        ok (with_env "BOILERPLATE_SKILLS" (Some root)
              (fun () -> Skills.read ~name:"demo" ~path:"reference.txt" ()))
      in
      assert (text = "shared reference"))

let test_invalid_skills_are_diagnostics () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "Upper" (simple "Upper" "Upper") "";
      make_skill root "bad--name" (simple "bad--name" "Bad") "";
      make_skill root "-leading" (simple "-leading" "Bad") "";
      make_skill root "trailing-" (simple "trailing-" "Bad") "";
      make_skill root "mismatch" (simple "other" "Mismatch") "";
      make_skill root "missing-description"
        "---\nname: missing-description\n---\nBody\n" "";
      make_skill root "long-description"
        ("---\nname: long-description\ndescription: "
         ^ String.make 1025 'x' ^ "\n---\nBody\n") "";
      make_skill root "unterminated"
        "---\nname: unterminated\ndescription: Missing close\n" "";
      make_skill root "malformed"
        "---\nname: malformed\ndescription: \"unterminated\n---\nBody\n" "";
      make_skill root "no-frontmatter" "plain text without frontmatter" "";
      Unix.mkdir (Filename.concat root "no-skill") 0o755;
      Unix.mkdir (Filename.concat root ".git") 0o755;
      Unix.mkdir (Filename.concat root "bugs") 0o755;
      write (Filename.concat root "ordinary.txt") "not a skill";
      let not_regular = Filename.concat root "not-regular" in
      Unix.mkdir not_regular 0o755;
      Unix.mkdir (Filename.concat not_regular "SKILL.md") 0o755;
      let fifo = Filename.concat root "fifo" in
      Unix.mkdir fifo 0o755;
      Unix.mkfifo (Filename.concat fifo "SKILL.md") 0o644;
      let linked_file = Filename.concat root "linked-file" in
      Unix.mkdir linked_file 0o755;
      Unix.symlink (Filename.concat directory "outside-secret")
        (Filename.concat linked_file "SKILL.md");
      write (Filename.concat directory "outside-secret") "secret";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (catalogue.Skills.entries = []);
      let diagnostics =
        List.map (fun diagnostic -> diagnostic.Skills.skill) catalogue.Skills.diagnostics
      in
      assert (List.sort String.compare diagnostics =
                List.sort String.compare
                  ["Upper"; "bad--name"; "-leading"; "trailing-"; "mismatch";
                   "missing-description"; "long-description"; "unterminated";
                   "malformed"; "no-frontmatter"; "not-regular"; "fifo";
                   "linked-file"]);
      assert (List.exists
                (fun diagnostic -> contains diagnostic.Skills.message "description")
                catalogue.Skills.diagnostics);
      assert (List.exists
                (fun diagnostic ->
                  diagnostic.Skills.skill = "malformed"
                  && contains diagnostic.Skills.message "line 3")
                catalogue.Skills.diagnostics);
      let formatted = Skills.format_catalogue catalogue in
      assert (contains formatted "Diagnostics:");
      assert (contains formatted "Upper:");
      let section =
        ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.catalogue_section)
      in
      assert (section = "## Skills\n");
      assert (not (contains section "Diagnostics:"));
      assert (not (List.exists
                     (fun diagnostic ->
                       List.mem diagnostic.Skills.skill
                         [".git"; "bugs"; "no-skill"; "ordinary.txt"])
                     catalogue.Skills.diagnostics)))

let test_quoted_blocks_metadata_and_allowed_tools () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "quoted"
        "---\nname: 'quoted'\ndescription: \"A \\\"quoted\\\" description\"\nlicense: 'MIT'\ncompatibility: >-\n  linux and python3\nmetadata:\n  author: 'example'\n  nested:\n    values:\n      - one\n      - \"two\"\nallowed-tools: Bash(read:*) Grep\n---\nBody\n" "";
      make_skill root "literal"
        "---\nname: literal\ndescription: |\n  First line\n  second line\nallowed-tools:\n  - Read\n  - Write\nmetadata:\n  version: \"1.0\"\n---\nBody\n" "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries =
                ["literal"; "quoted"]);
      assert (catalogue.Skills.diagnostics = []);
      assert ((List.nth catalogue.Skills.entries 1).Skills.description =
                "A \"quoted\" description");
      assert (contains (List.hd catalogue.Skills.entries).Skills.description "First line\nsecond line\n"))

let test_malformed_yaml_is_an_error () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "empty-block"
        "---\nname: empty-block\ndescription: >-\n---\nBody\n" "";
      make_skill root "flow-scalar"
        "---\nname: flow-scalar\ndescription: [unterminated\n---\nBody\n" "";
      make_skill root "numeric" (simple "numeric" "123") "";
      make_skill root "boolean" (simple "boolean" "true") "";
      make_skill root "null" (simple "null" "null") "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (catalogue.Skills.entries = []);
      assert (List.length catalogue.Skills.diagnostics = 5);
      assert (List.exists
                (fun diagnostic ->
                  diagnostic.Skills.skill = "empty-block"
                  && contains diagnostic.Skills.message "description")
                catalogue.Skills.diagnostics);
      assert (List.exists
                (fun diagnostic ->
                  diagnostic.Skills.skill = "flow-scalar"
                  && contains diagnostic.Skills.message "malformed YAML")
                catalogue.Skills.diagnostics))

let test_yaml_restricted_forms_and_line_numbers () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      let invalid =
        [ "duplicate",
          "---\nname: duplicate\ndescription: Duplicate\nname: again\n---\n";
          "alias",
          "---\nname: alias\ndescription: Alias\nlicense: *missing\n---\n";
          "anchor",
          "---\nname: anchor\ndescription: Anchor\nlicense: &x MIT\n---\n";
          "tag",
          "---\nname: tag\ndescription: Tag\nlicense: !!str MIT\n---\n";
          "flow",
          "---\nname: flow\ndescription: Flow\nmetadata: {author: example}\n---\n";
          "complex-key",
          "---\nname: complex-key\ndescription: Complex\n? [one, two]\n: value\n---\n";
          "multiple",
          "---\nname: multiple\ndescription: Multiple\n--- # second\nname: other\n---\n";
          "unicode",
          "---\nname: unicode\ndescription: Unicode\nlicense: \"\\u0041\"\n---\n";
          "multiline",
          "---\nname: multiline\ndescription: Multiline\nlicense: \"first\n  second\"\n---\n";
          "block-indent",
          "---\nname: block-indent\ndescription: Block\nlicense: |2\n  MIT\n---\n";
          "sequence-block",
          "---\nname: sequence-block\ndescription: Sequence\nallowed-tools:\n  - |\n    Read\n---\n";
          "sentinel-exhausted",
          "---\nname: sentinel-exhausted\ndescription: \"^~;=_abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ\"\nlicense: MIT: extra\n---\n" ]
      in
      List.iter (fun (name, frontmatter) -> make_skill root name frontmatter "") invalid;
      make_skill root "plain-scalars"
        "---\nname: plain-scalars\ndescription: yes\nlicense: on\nallowed-tools: off\n---\n" "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries =
                ["plain-scalars"]);
      assert
        ((List.hd catalogue.Skills.entries).Skills.description = "yes");
      let expect_diagnostic name fragment =
        match
          List.find_opt
            (fun diagnostic -> diagnostic.Skills.skill = name)
            catalogue.Skills.diagnostics
        with
        | Some diagnostic ->
          assert (contains diagnostic.Skills.message fragment)
        | None -> failwith ("missing diagnostic for " ^ name)
      in
      List.iter
        (fun (name, _) ->
          match
            List.find_opt
              (fun diagnostic -> diagnostic.Skills.skill = name)
              catalogue.Skills.diagnostics
          with
          | Some _ -> ()
          | None -> failwith ("unexpectedly accepted " ^ name))
        invalid;
      expect_diagnostic "duplicate" "duplicate mapping key: name";
      expect_diagnostic "duplicate" "line 4";
      expect_diagnostic "alias" "aliases are unsupported";
      expect_diagnostic "alias" "line 4";
      expect_diagnostic "anchor" "anchors and tags are unsupported";
      expect_diagnostic "tag" "anchors and tags are unsupported";
      expect_diagnostic "flow" "flow collections are unsupported";
      expect_diagnostic "complex-key" "non-scalar mapping keys are unsupported";
      expect_diagnostic "complex-key" "line 4";
      expect_diagnostic "multiple" "multiple YAML documents are unsupported";
      expect_diagnostic "unicode" "unsupported escape sequence";
      expect_diagnostic "unicode" "line 4";
      expect_diagnostic "multiline" "multiline quoted scalars are unsupported";
      expect_diagnostic "multiline" "line 4";
      expect_diagnostic "block-indent" "unsupported block scalar header";
      expect_diagnostic "sequence-block" "block scalars are only supported as mapping values";
      expect_diagnostic "sentinel-exhausted" "no available YAML sentinel")

let test_missing_root_and_environment_default () =
  with_temp_dir (fun directory ->
      let missing = Filename.concat directory "missing" in
      with_env "BOILERPLATE_SKILLS" (Some missing) (fun () ->
          expect_error "cannot read skills root" (Skills.list ());
          expect_error "cannot read skills root"
            (Skills.read ~name:"demo" ());
          expect_error "cannot read skills root" (Skills.catalogue_section ()));
      with_env "BOILERPLATE_SKILLS" None (fun () ->
          assert (Skills.configured_root () = "./skills"));
      with_env "BOILERPLATE_SKILLS" (Some "") (fun () ->
          assert (Skills.configured_root () = "./skills"));
      with_env "BOILERPLATE_SKILLS" (Some "relative-skills") (fun () ->
          assert (Skills.configured_root () = "relative-skills")))

let test_resource_confinement_and_types () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "demo" (simple "demo" "Demo") "";
      let skill = Filename.concat root "demo" in
      let references = Filename.concat skill "references" in
      let scripts = Filename.concat skill "scripts" in
      let assets = Filename.concat skill "assets" in
      Unix.mkdir references 0o755;
      Unix.mkdir scripts 0o755;
      Unix.mkdir assets 0o755;
      write (Filename.concat references "ok.txt") "reference";
      write (Filename.concat scripts "run.sh") "#!/bin/sh\n";
      write (Filename.concat assets "ok.txt") "asset";
      let outside = Filename.concat directory "outside" in
      Unix.mkdir outside 0o755;
      write (Filename.concat outside "secret.txt") "secret";
      Unix.symlink (Filename.concat outside "secret.txt")
        (Filename.concat references "escape.txt");
      Unix.symlink outside (Filename.concat references "escape-dir");
      let read path =
        with_env "BOILERPLATE_SKILLS" (Some root)
          (fun () -> Skills.read ~name:"demo" ~path ())
      in
      assert (ok (read "references/ok.txt") = "reference");
      assert (ok (read "scripts/run.sh") = "#!/bin/sh\n");
      assert (ok (read "assets/ok.txt") = "asset");
      expect_error "traversal" (read "../outside/secret.txt");
      expect_error "traversal" (read "references/../../outside/secret.txt");
      expect_error "relative" (read "/etc/passwd");
      expect_error "relative" (read "..\\outside\\secret.txt");
      expect_error "escapes" (read "references/escape.txt");
      expect_error "escapes" (read "references/escape-dir/secret.txt");
      expect_error "not a regular file" (read "references");
      ignore skill)

let test_size_limits () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "huge"
        ("---\nname: huge\ndescription: Huge\n---\n"
         ^ String.make (Skills.max_file_bytes + 1) 'x') "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (catalogue.Skills.entries = []);
      assert (List.length catalogue.Skills.diagnostics = 1);
      assert (contains (List.hd catalogue.Skills.diagnostics).Skills.message "exceeds");
      make_skill root "resource" (simple "resource" "Resource") "";
      let skill = Filename.concat root "resource" in
      write (Filename.concat skill "large.txt")
        (String.make (Skills.max_file_bytes + 1) 'x');
      expect_error "exceeds"
        (with_env "BOILERPLATE_SKILLS" (Some root)
           (fun () -> Skills.read ~name:"resource" ~path:"large.txt" ()));
      make_skill root "frontmatter"
        ("---\nname: frontmatter\ndescription: Frontmatter\nmetadata:\n  value: \""
         ^ String.make Skills.max_frontmatter_bytes 'x' ^ "\"\n---\nBody\n") "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.exists
                (fun diagnostic ->
                  diagnostic.Skills.skill = "frontmatter"
                  && contains diagnostic.Skills.message "frontmatter exceeds")
                catalogue.Skills.diagnostics))

let fixture_path name =
  let filename = "skill_" ^ name ^ ".md" in
  let candidates =
    [Filename.concat (Filename.dirname Sys.executable_name) filename;
     filename;
     Filename.concat "fixtures" filename;
     Filename.concat "_build/default/test" filename]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some path -> path
  | None -> failwith ("checked-in skill fixture not found: " ^ String.concat ", " candidates)

let test_checked_in_frontmatter_fixture () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      let names = ["double"; "folded"; "literal"; "plain"; "quoted"] in
      List.iter
        (fun name ->
          let skill = Filename.concat root name in
          Unix.mkdir skill 0o755;
          write (Filename.concat skill "SKILL.md") (read (fixture_path name)))
        names;
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries = names);
      assert (catalogue.Skills.diagnostics = []);
      let descriptions =
        List.map (fun entry -> entry.Skills.name, entry.Skills.description)
          catalogue.Skills.entries
      in
      assert (List.assoc "double" descriptions = "A \"double\" description");
      assert (List.assoc "folded" descriptions = "First folded part second folded part");
      assert (List.assoc "plain" descriptions = "Plain description with Trigger: plain text.");
      assert (List.assoc "quoted" descriptions = "A 'quoted' description");
      assert (contains (List.assoc "literal" descriptions)
                "First literal line\nsecond literal line\n"))

let test_optional_corpus () =
  match Sys.getenv_opt "BOILERPLATE_SKILLS_CORPUS" with
  | None | Some "" -> ()
  | Some root ->
    let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
    assert (catalogue.Skills.entries <> []);
    if catalogue.Skills.diagnostics <> [] then (
      let messages =
        List.map
          (fun diagnostic ->
            diagnostic.Skills.skill ^ ": " ^ diagnostic.Skills.message)
          catalogue.Skills.diagnostics
        |> String.concat "; "
      in
      failwith ("corpus diagnostics: " ^ messages));
    if Sys.getenv_opt "BOILERPLATE_SKILLS_CORPUS_VERBOSE" = Some "1" then
      List.iter
        (fun entry ->
          match
            with_env "BOILERPLATE_SKILLS" (Some root)
              (fun () -> Skills.read_detailed ~name:entry.Skills.name ())
          with
          | Ok result ->
            List.iter
              (fun warning ->
                Printf.printf "resource warning %s: %s\n" entry.Skills.name warning)
              result.Skills.warnings
          | Error error -> failwith error)
        catalogue.Skills.entries

let test_name_boundary () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      let exact = String.make 64 'a' in
      let over = String.make 65 'b' in
      make_skill root exact (simple exact "Boundary") "";
      make_skill root over (simple over "Boundary") "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries = [exact]);
      assert (List.map (fun diagnostic -> diagnostic.Skills.skill)
                catalogue.Skills.diagnostics = [over]))

let test_description_boundary () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "exact" (simple "exact" (String.make 1024 'd')) "";
      make_skill root "over" (simple "over" (String.make 1025 'd')) "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries = ["exact"]);
      assert (List.map (fun diagnostic -> diagnostic.Skills.skill)
                catalogue.Skills.diagnostics = ["over"]))

let compatibility_skill name length =
  "---\nname: " ^ name ^ "\ndescription: Compatibility\ncompatibility: "
  ^ String.make length 'c' ^ "\n---\n"

let test_compatibility_boundary () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "exact" (compatibility_skill "exact" 500) "";
      make_skill root "over" (compatibility_skill "over" 501) "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries = ["exact"]);
      assert (List.length catalogue.Skills.diagnostics = 1);
      assert (contains (List.hd catalogue.Skills.diagnostics).Skills.message "compatibility"))

let frontmatter_with_size name target =
  let base = "---\nname: " ^ name ^ "\ndescription: Boundary\n" in
  let closing = "---\n" in
  let padding = target - String.length base - String.length closing in
  assert (padding >= 2);
  base ^ "#" ^ String.make (padding - 2) 'x' ^ "\n" ^ closing

let test_frontmatter_boundary () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      make_skill root "exact"
        (frontmatter_with_size "exact" Skills.max_frontmatter_bytes) "";
      make_skill root "over"
        (frontmatter_with_size "over" (Skills.max_frontmatter_bytes + 1)) "";
      let catalogue = ok (with_env "BOILERPLATE_SKILLS" (Some root) Skills.list) in
      assert (List.map (fun entry -> entry.Skills.name) catalogue.Skills.entries = ["exact"]);
      assert (List.length catalogue.Skills.diagnostics = 1);
      assert (contains (List.hd catalogue.Skills.diagnostics).Skills.message
                "frontmatter exceeds"))

let () =
  test_checked_in_frontmatter_fixture ();
  test_optional_corpus ();
  test_direct_discovery_and_catalogue ();
  test_shared_tree_symlink ();
  test_invalid_skills_are_diagnostics ();
  test_quoted_blocks_metadata_and_allowed_tools ();
  test_malformed_yaml_is_an_error ();
  test_yaml_restricted_forms_and_line_numbers ();
  test_missing_root_and_environment_default ();
  test_resource_confinement_and_types ();
  test_size_limits ();
  test_name_boundary ();
  test_description_boundary ();
  test_compatibility_boundary ();
  test_frontmatter_boundary ();
  print_endline "test_skills: ok"
