module Inputs = Ocaml_agent.Inputs

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-inputs" "" in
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
      assert (ok (Inputs.list_skills ~root:skills) = ["demo"]);
      (match Inputs.read_skill ~root:skills ~name:"linked" with
       | Error _ -> ()
       | Ok _ -> failwith "skill symlink escaped its root");
      let outside_file = Filename.concat outside "secret.md" in
      write outside_file "secret";
      Unix.symlink outside_file (Filename.concat memory "link.md");
      match Inputs.read_memory ~root:memory ~relative_path:"link.md" with
      | Error _ -> ()
      | Ok _ -> failwith "memory symlink escaped its root")

let () =
  test_skill_and_memory_reads ();
  print_endline "test_inputs: ok"
