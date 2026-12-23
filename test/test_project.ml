module Project = Ocaml_agent.Project

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-project-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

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

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    f

let test_canonical_directory_accepts_relative_directory () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let previous = Sys.getcwd () in
      Fun.protect
        ~finally:(fun () -> Unix.chdir previous)
        (fun () ->
          Unix.chdir directory;
          assert (ok (Project.canonical_directory "project") = Unix.realpath project)))

let test_canonical_directory_rejects_file () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "file" in
      write path "content";
      expect_error "is not a directory" (Project.canonical_directory path))

let test_canonical_directory_rejects_symlink_to_file () =
  with_temp_dir (fun directory ->
      let target = Filename.concat directory "target" in
      let link = Filename.concat directory "link" in
      write target "content";
      Unix.symlink target link;
      expect_error "is not a directory" (Project.canonical_directory link))

let test_canonical_directory_rejects_symlink_to_root () =
  with_temp_dir (fun directory ->
      let link = Filename.concat directory "root-link" in
      Unix.symlink "/" link;
      expect_error "filesystem root" (Project.canonical_directory link))

let test_parse_read_only_trims_and_folds_case () =
  assert (ok (Project.parse_read_only " TrUe ") = true);
  assert (ok (Project.parse_read_only " 1 ") = true);
  assert (ok (Project.parse_read_only " FaLsE ") = false);
  assert (ok (Project.parse_read_only " 0 ") = false);
  assert (ok (Project.parse_read_only "") = false);
  expect_error "must be true, false, 1, or 0"
    (Project.parse_read_only "invalid")

let test_invalid_read_only_without_project_is_an_error () =
  with_env "OCAML_AGENT_PROJECT_DIR" None (fun () ->
    with_env "OCAML_AGENT_PROJECT_READ_ONLY" (Some "invalid") (fun () ->
      expect_error "OCAML_AGENT_PROJECT_READ_ONLY" (Project.of_env ())))

let test_validate_session_dir_rejects_equal_and_ancestor () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let project = Filename.concat directory "project" in
      Unix.mkdir sessions 0o755;
      Unix.mkdir project 0o755;
      let ancestor = { Project.directory = directory; read_only = false; default = false } in
      expect_error "outside the attached project"
        (Project.validate_session_dir ancestor ~session_dir:sessions);
      let default_ancestor =
        { Project.directory = directory; read_only = false; default = true }
      in
      assert (ok (Project.validate_session_dir default_ancestor ~session_dir:sessions) = ());
      let equal = { Project.directory = sessions; read_only = false; default = false } in
      expect_error "outside the attached project"
        (Project.validate_session_dir equal ~session_dir:sessions);
      let descendant = Filename.concat sessions "attached" in
      Unix.mkdir descendant 0o755;
      let child = { Project.directory = descendant; read_only = false; default = false } in
      assert (ok (Project.validate_session_dir child ~session_dir:sessions) = ()))

let () =
  test_canonical_directory_accepts_relative_directory ();
  test_canonical_directory_rejects_file ();
  test_canonical_directory_rejects_symlink_to_file ();
  test_canonical_directory_rejects_symlink_to_root ();
  test_parse_read_only_trims_and_folds_case ();
  test_invalid_read_only_without_project_is_an_error ();
  test_validate_session_dir_rejects_equal_and_ancestor ();
  print_endline "test_project: ok"
