module Tool = Ocaml_agent.Tool

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  (* lstat, not is_directory: a symlink to a directory must be unlinked,
     never followed. *)
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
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

let expect_error fragment result =
  match result with
  | Error error ->
    assert
      (let fragment_length = String.length fragment in
       let rec loop index =
         index + fragment_length <= String.length error
         && (String.sub error index fragment_length = fragment || loop (index + 1))
       in
       loop 0)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let test_execute_validation () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      expect_error "no command supplied"
        (Tool.execute ~session_dir:directory ~id:"demo" ~argv:[]);
      expect_error (Unix.error_message Unix.ENOENT)
        (Tool.execute ~session_dir:(Filename.concat directory "nope") ~id:"demo"
           ~argv:["/bin/true"]);
      expect_error "executable is not runnable"
        (let plain = Filename.concat directory "plain" in
         write plain "#!/bin/sh\nexec \"$@\"\n";
         Unix.chmod plain 0o644;
         Unix.putenv "OCAML_AGENT_SANDBOX" plain;
         Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]);
      expect_error "must resolve to a regular executable file"
        (Unix.putenv "OCAML_AGENT_SANDBOX" workspace;
         Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]);
      expect_error "workspace escapes the session directory"
        (Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
         Unix.rmdir workspace;
         Unix.symlink "/" workspace;
         Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]);
      Sys.remove workspace;
      expect_error "tool output exceeds 1 MiB"
        (Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
         Unix.mkdir workspace 0o755;
         Tool.execute ~session_dir:directory ~id:"demo"
           ~argv:["/bin/sh"; "-c"; "head -c 1048577 /dev/zero"]))

let test_execute_timeout_validation () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      List.iter
        (fun value ->
          Unix.putenv "OCAML_AGENT_TOOL_TIMEOUT" value;
          expect_error "OCAML_AGENT_TOOL_TIMEOUT must be a positive integer"
            (Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]))
        ["abc"; "0"; "-1"];
      Unix.putenv "OCAML_AGENT_TOOL_TIMEOUT" "10")

let test_execute_sandbox_unset_via_child () =
  (* Tool.execute reads OCAML_AGENT_SANDBOX from the process environment;
     run main.exe shell with the variable filtered out of the child env. *)
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let env =
        List.filter
          (fun entry -> not (String.starts_with ~prefix:"OCAML_AGENT_SANDBOX=" entry))
          (Array.to_list (Unix.environment ()))
        |> Array.of_list
      in
      let exe =
        Unix.realpath
          (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")
      in
      let arguments =
        [| exe; "--session-dir"; directory; "shell"; "demo"; "/bin/true" |]
      in
      let server_out, server_in, server_err =
        Unix.open_process_args_full exe arguments env
      in
      close_out server_in;
      let read_channel channel =
        let fd = Unix.descr_of_in_channel channel in
        let buffer = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let rec loop () =
          let count = Unix.read fd chunk 0 (Bytes.length chunk) in
          if count > 0 then (
            Buffer.add_subbytes buffer chunk 0 count;
            loop ())
        in
        loop ();
        Buffer.contents buffer
      in
      let _output = read_channel server_out in
      let errors = read_channel server_err in
      let status = Unix.close_process_full (server_out, server_in, server_err) in
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert
        (let fragment = "OCAML_AGENT_SANDBOX is not set" in
         let rec loop index =
           index + String.length fragment <= String.length errors
           && (String.sub errors index (String.length fragment) = fragment
               || loop (index + 1))
         in
         loop 0))

let () =
  test_execute_captures_output_and_status ();
  test_sandbox_path_must_be_absolute ();
  test_execute_validation ();
  test_execute_timeout_validation ();
  test_execute_sandbox_unset_via_child ();
  print_endline "test_tool: ok"
