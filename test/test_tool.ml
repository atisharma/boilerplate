module Tool = Ocaml_agent.Tool

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if Sys.is_directory path then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-tool" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let test_execute_captures_output_and_status () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      let output = ok (Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/sh"; "-c"; "printf hello"]) in
      assert (output.Tool.stdout = "hello");
      assert (output.Tool.exit_code = 0);
      let output =
        ok (Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/sh"; "-c"; "printf error >&2; exit 3"])
      in
      assert (output.Tool.exit_code = 3);
      assert (output.Tool.stderr = "error"))

let test_sandbox_path_must_be_absolute () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" "sandbox.sh";
      match Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"] with
      | Error _ -> ()
      | Ok _ -> failwith "relative sandbox path was accepted")

let () =
  test_execute_captures_output_and_status ();
  test_sandbox_path_must_be_absolute ();
  print_endline "test_tool: ok"
