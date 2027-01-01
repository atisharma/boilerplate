module Inputs = Boilerplate.Inputs

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-inputs" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let test_skill_and_memory_reads () =
  with_temp_dir (fun directory ->
      let skills = Filename.concat directory "skills" in
      Unix.mkdir skills 0o755;
      let demo = Filename.concat skills "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md") "skill text";
      assert (ok (Inputs.list_skills ~root:skills) = ["demo"]);
      assert (ok (Inputs.read_skill ~root:skills ~name:"demo") = "skill text");
      let memory = Filename.concat directory "memory" in
      Unix.mkdir memory 0o755;
      let subjects = Filename.concat memory "subjects" in
      Unix.mkdir subjects 0o755;
      write (Filename.concat memory "MEMORY.md") "memory text";
      write (Filename.concat subjects "topic.md") "topic text";
      assert (ok (Inputs.read_memory ~root:memory ~relative_path:"MEMORY.md") = "memory text");
      assert (ok (Inputs.read_memory ~root:memory ~relative_path:"subjects/topic.md") = "topic text");
      (match Inputs.read_memory ~root:memory ~relative_path:"../secret" with
       | Error _ -> ()
       | Ok _ -> failwith "memory traversal was accepted");
      (match Inputs.read_memory ~root:memory ~relative_path:"/etc/passwd" with
       | Error _ -> ()
       | Ok _ -> failwith "absolute memory path was accepted");
      let outside = Filename.concat directory "outside" in
      Unix.mkdir outside 0o755;
      write (Filename.concat outside "SKILL.md") "outside skill";
      Unix.symlink outside (Filename.concat skills "linked");
      assert (ok (Inputs.list_skills ~root:skills) = ["demo"; "linked"]);
      assert (ok (Inputs.read_skill ~root:skills ~name:"linked") = "outside skill");
      let escaping = Filename.concat skills "escaping" in
      Unix.mkdir escaping 0o755;
      Unix.symlink (Filename.concat outside "SKILL.md")
        (Filename.concat escaping "SKILL.md");
      assert (ok (Inputs.list_skills ~root:skills) = ["demo"; "linked"]);
      (match Inputs.read_skill ~root:skills ~name:"escaping" with
       | Error _ -> ()
       | Ok _ -> failwith "skill file symlink escaped its resolved directory");
      let outside_file = Filename.concat outside "secret.md" in
      write outside_file "secret";
      Unix.symlink outside_file (Filename.concat memory "link.md");
      match Inputs.read_memory ~root:memory ~relative_path:"link.md" with
      | Error _ -> ()
      | Ok _ -> failwith "memory symlink escaped its root")

let contains text fragment =
  let fragment_length = String.length fragment in
  let rec loop index =
    index + fragment_length <= String.length text
    && (String.sub text index fragment_length = fragment || loop (index + 1))
  in
  loop 0

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let test_invalid_skill_names_and_missing_roots () =
  with_temp_dir (fun directory ->
      let skills = Filename.concat directory "skills" in
      Unix.mkdir skills 0o755;
      List.iter
        (fun name ->
          match Inputs.read_skill ~root:skills ~name with
          | Error error -> assert (error = "invalid skill name")
          | Ok _ -> failwith ("invalid skill name was accepted: " ^ name))
        [""; "."; ".."; "a/b"; "a\\b"; "a/b/c"];
      let expect_any_error result =
        match result with
        | Error _ -> ()
        | Ok _ -> failwith "input was accepted"
      in
      let expect_resolve_error result =
        match result with
        | Error error -> assert (String.starts_with ~prefix:"cannot resolve directory" error)
        | Ok _ -> failwith "missing root was accepted"
      in
      expect_any_error (Inputs.read_skill ~root:skills ~name:"missing");
      expect_resolve_error
        (Inputs.read_skill ~root:(Filename.concat directory "nope") ~name:"demo");
      expect_resolve_error (Inputs.list_skills ~root:(Filename.concat directory "nope")))

let test_list_skills_filters_non_skills () =
  with_temp_dir (fun directory ->
      let skills = Filename.concat directory "skills" in
      Unix.mkdir skills 0o755;
      write (Filename.concat skills "plain-file") "not a skill";
      let empty = Filename.concat skills "empty-dir" in
      Unix.mkdir empty 0o755;
      let beta = Filename.concat skills "beta" in
      Unix.mkdir beta 0o755;
      write (Filename.concat beta "SKILL.md") "beta skill";
      let alpha = Filename.concat skills "alpha" in
      Unix.mkdir alpha 0o755;
      write (Filename.concat alpha "SKILL.md") "alpha skill";
      assert (ok (Inputs.list_skills ~root:skills) = ["alpha"; "beta"]);
      match Inputs.read_skill ~root:skills ~name:"empty-dir" with
      | Error _ -> ()
      | Ok _ -> failwith "skill directory without SKILL.md was accepted")

let test_memory_dot_components_and_root_self () =
  with_temp_dir (fun directory ->
      let memory = Filename.concat directory "memory" in
      Unix.mkdir memory 0o755;
      write (Filename.concat memory "MEMORY.md") "memory text";
      (match Inputs.read_memory ~root:memory ~relative_path:"./MEMORY.md" with
       | Ok value -> assert (value = "memory text")
       | Error error -> failwith ("./MEMORY.md rejected: " ^ error));
      let expect_root_escape = function
        | Error error -> assert (error = "path is not a regular file")
        | Ok _ -> failwith "memory root itself was accepted"
      in
      expect_root_escape (Inputs.read_memory ~root:memory ~relative_path:"."))

let test_read_text_size_limit () =
  with_temp_dir (fun directory ->
      let memory = Filename.concat directory "memory" in
      Unix.mkdir memory 0o755;
      let channel = open_out_bin (Filename.concat memory "huge.md") in
      output_string channel (String.make (16 * 1024 * 1024 + 1) 'x');
      close_out channel;
      expect_error "file exceeds 16 MiB"
        (Inputs.read_memory ~root:memory ~relative_path:"huge.md"))

let () =
  test_skill_and_memory_reads ();
  test_invalid_skill_names_and_missing_roots ();
  test_list_skills_filters_non_skills ();
  test_memory_dot_components_and_root_self ();
  test_read_text_size_limit ();
  print_endline "test_inputs: ok"
