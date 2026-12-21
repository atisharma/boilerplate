module Process = Ocaml_agent.Process
module Util = Ocaml_agent.Util

let with_temp_file suffix f =
  let path = Filename.temp_file "ocaml-agent-process" suffix in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () -> f path)

let test_empty_argv () =
  match Process.run [] with
  | Error error -> assert (error = "no command supplied")
  | Ok _ -> failwith "empty argv was accepted"

let test_exit_status_and_redirects () =
  with_temp_file ".out" (fun stdout_path ->
      with_temp_file ".err" (fun stderr_path ->
          let status =
            match
              Process.run ~stdout:stdout_path ~stderr:stderr_path
                ["/bin/sh"; "-c"; "printf out; printf err >&2; exit 3"]
            with
            | Ok status -> status
            | Error error -> failwith error
          in
          assert (status = 3);
          assert (Util.read_text stdout_path = Ok "out");
          assert (Util.read_text stderr_path = Ok "err")))

let test_stdin_file_is_not_truncated () =
  with_temp_file ".in" (fun input_path ->
      assert (Util.write_text input_path "payload" = Ok ());
      let status =
        match Process.run ~stdin:input_path ["/bin/cat"] with
        | Ok status -> status
        | Error error -> failwith error
      in
      assert (status = 0);
      assert (Util.read_text input_path = Ok "payload"))

let test_signal_status_matches_sys_command () =
  let command = "kill -TERM $$" in
  let expected = Sys.command command in
  assert (expected = 255);
  let actual =
    match Process.run ["/bin/sh"; "-c"; command] with
    | Ok status -> status
    | Error error -> failwith error
  in
  if actual <> expected then
    failwith
      (Printf.sprintf "signal status %d does not match Sys.command status %d"
         actual expected)

let test_on_stdout_delivers_and_conflict () =
  let chunks = Buffer.create 16 in
  let status =
    match
      Process.run
        ~on_stdout:(fun chunk -> Buffer.add_string chunks chunk)
        ["/bin/sh"; "-c"; "printf hello"]
    with
    | Ok status -> status
    | Error error -> failwith error
  in
  assert (status = 0);
  assert (Buffer.contents chunks = "hello");
  with_temp_file ".out" (fun output_path ->
      match
        Process.run ~stdout:output_path ~on_stdout:(fun _ -> ()) ["/bin/true"]
      with
      | Error error ->
        assert (error = "stdout file and on_stdout cannot be combined")
      | Ok _ -> failwith "stdout file and on_stdout were accepted together")

let test_missing_executable () =
  (* A failed exec exits the child with status 127, as Sys.command does. *)
  match Process.run ["/nonexistent/ocaml-agent-no-such-program"] with
  | Ok 127 -> ()
  | Ok status -> failwith (Printf.sprintf "unexpected status %d" status)
  | Error error -> failwith error

let () =
  test_empty_argv ();
  test_exit_status_and_redirects ();
  test_stdin_file_is_not_truncated ();
  test_signal_status_matches_sys_command ();
  test_on_stdout_delivers_and_conflict ();
  test_missing_executable ();
  print_endline "test_process: ok"
