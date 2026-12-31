module Session_id = Boilerplate.Session_id
module Store = Boilerplate.Store

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-session-id-test" "" in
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

let hex_char = function
  | '0' .. '9' | 'a' .. 'f' -> true
  | _ -> false

let has_hash_suffix id =
  let length = String.length id in
  length >= 9 && id.[length - 9] = '-'
  && String.for_all hex_char (String.sub id (length - 8) 8)

let test_canonical_path_id () =
  assert
    (Session_id.of_canonical_path "/home/user/projects/boilerplate"
     = "home-user-projects-boilerplate-d584487f");
  assert (Session_id.of_canonical_path "/" = "root-6666cd76");
  assert (Store.valid_id (Session_id.of_canonical_path "/"))

let test_slug_collision_resistance () =
  let dashed = Session_id.of_canonical_path "/a/b-c" in
  let nested = Session_id.of_canonical_path "/a/b/c" in
  assert (String.starts_with ~prefix:"a-b-c-" dashed);
  assert (String.starts_with ~prefix:"a-b-c-" nested);
  assert (dashed <> nested);
  assert (Store.valid_id dashed);
  assert (Store.valid_id nested)

let test_slug_normalization_and_bound () =
  let normalized = Session_id.of_canonical_path "/A//B__C" in
  assert (String.starts_with ~prefix:"a-b-c-" normalized);
  assert (not (contains normalized "--"));
  let long = Session_id.of_canonical_path ("/" ^ String.make 120 'x') in
  assert (String.length long = 89);
  assert (String.starts_with ~prefix:(String.make 80 'x' ^ "-") long);
  assert (has_hash_suffix long);
  assert (Store.valid_id long);
  let unicode = Session_id.of_canonical_path "/tmp/a b/\xc3\xa9" in
  assert (String.length unicode = 16);
  assert (String.starts_with ~prefix:"tmp-a-b-" unicode);
  assert (not (contains unicode "--"));
  assert (has_hash_suffix unicode);
  assert (Store.valid_id unicode)

let test_directory_canonicalization () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "Project Name" in
      Unix.mkdir project 0o755;
      let link = Filename.concat directory "project-link" in
      Unix.symlink project link;
      let id = ok (Session_id.of_directory project) in
      let linked = ok (Session_id.of_directory link) in
      assert (id = linked);
      assert (contains id "project-name");
      assert (Store.valid_id id);
      let file = Filename.concat directory "not-a-directory" in
      let channel = open_out file in
      close_out channel;
      (match Session_id.of_directory file with
       | Error _ -> ()
       | Ok _ -> failwith "accepted a regular file as a working directory");
      match Session_id.of_directory (Filename.concat directory "missing") with
      | Error _ -> ()
      | Ok _ -> failwith "accepted a missing directory as a working directory")

let () =
  test_canonical_path_id ();
  test_slug_collision_resistance ();
  test_slug_normalization_and_bound ();
  test_directory_canonicalization ();
  print_endline "test_session_id: ok"
