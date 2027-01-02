module Process = Boilerplate.Process
module Cancel = Boilerplate.Cancel
module Util = Boilerplate.Util

let with_temp_file suffix f =
  let path = Filename.temp_file "boilerplate-process" suffix in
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

let test_default_stdin_is_dev_null () =
  with_temp_file ".out" (fun output_path ->
      let input_read, input_write = Unix.pipe () in
      match Unix.fork () with
      | 0 ->
        (try
           Unix.close input_write;
           Unix.dup2 input_read Unix.stdin;
           Unix.close input_read;
           let status =
             match Process.run ~stdout:output_path ["/bin/cat"] with
             | Ok status -> status
             | Error _ -> 127
           in
           let output_is_empty = Util.read_text output_path = Ok "" in
           Unix._exit (if status = 0 && output_is_empty then 0 else 1)
         with _ -> Unix._exit 2)
      | pid ->
        Unix.close input_read;
        let payload = Bytes.of_string "payload" in
        ignore (Unix.write input_write payload 0 (Bytes.length payload));
        Unix.close input_write;
        let _, status = Unix.waitpid [] pid in
        assert (status = Unix.WEXITED 0))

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

let test_exclude_env_without_overrides () =
  let name = "BOILERPLATE_TEST_EXCLUDE_ENV" in
  let previous = Sys.getenv_opt name in
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv name (match previous with Some value -> value | None -> ""))
    (fun () ->
      Unix.putenv name "inherited";
      with_temp_file ".out" (fun output ->
          let status =
            match
              Process.run ~exclude_env:[name] ~stdout:output
                ["/bin/sh"; "-c";
                 "printf '%s' \"${BOILERPLATE_TEST_EXCLUDE_ENV-unset}\""]
            with
            | Ok status -> status
            | Error error -> failwith error
          in
          assert (status = 0);
          assert (Util.read_text output = Ok "unset")))

let test_missing_executable () =
  (* A failed exec exits the child with status 127, as Sys.command does. *)
  match Process.run ["/nonexistent/boilerplate-no-such-program"] with
  | Ok 127 -> ()
  | Ok status -> failwith (Printf.sprintf "unexpected status %d" status)
  | Error error -> failwith error

let process_is_live pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  if not (Sys.file_exists path) then false
  else
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        match input_line channel with
        | line -> (
          match String.rindex_opt line ')' with
          | None -> true
          | Some close ->
            let rest =
              String.sub line (close + 1) (String.length line - close - 1)
              |> String.trim
            in
            rest = "" || rest.[0] <> 'Z')
        | exception End_of_file -> false)

let read_pid path =
  match Util.read_text path with
  | Ok text -> int_of_string (String.trim text)
  | Error error -> failwith error

let wait_for_pid path =
  let deadline = Unix.gettimeofday () +. 5. in
  let rec loop () =
    match Util.read_text path with
    | Ok text when String.trim text <> "" -> int_of_string (String.trim text)
    | _ when Unix.gettimeofday () < deadline ->
      ignore (Unix.select [] [] [] 0.01);
      loop ()
    | _ -> failwith ("timed out waiting for PID file " ^ path)
  in
  loop ()

let test_cancel_kills_child_tree () =
  with_temp_file ".sh" (fun script ->
      with_temp_file ".pid" (fun pid_path ->
          with_temp_file ".child.pid" (fun child_pid_path ->
              let script_text =
                Printf.sprintf
                  "#!/bin/sh\necho $$ > %s\nsleep 30 &\necho $! > %s\nprintf 'started\\n'\nwait\n"
                  pid_path child_pid_path
              in
              assert (Util.write_text script script_text = Ok ());
              Unix.chmod script 0o755;
              let requested = ref false in
              let result =
                Process.run
                  ~on_stdout:(fun chunk ->
                    if not !requested then (
                      requested := true;
                      Cancel.request_cancel ());
                    ignore chunk)
                  [script]
              in
              Fun.protect
                ~finally:(fun () ->
                  Cancel.reset_cancel ();
                  let kill pid =
                    try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ()
                  in
                  if Sys.file_exists pid_path then kill (read_pid pid_path);
                  if Sys.file_exists child_pid_path then kill (read_pid child_pid_path))
                (fun () ->
                  assert !requested;
                  assert (result = Error Cancel.cancellation_message);
                  let pid = read_pid pid_path in
                  let child_pid = read_pid child_pid_path in
                  assert (not (process_is_live pid));
                  assert (not (process_is_live child_pid))))))

let test_cancel_kills_late_descendant () =
  with_temp_file ".sh" (fun script ->
      with_temp_file ".parent.pid" (fun parent_pid_path ->
          with_temp_file ".late.pid" (fun late_pid_path ->
              let script_text =
                Printf.sprintf
                  "#!/bin/sh\ntrap 'sleep 30 & echo $! > %s' TERM\necho $$ > %s\nprintf 'started\\n'\nwhile :; do :; done\n"
                  late_pid_path parent_pid_path
              in
              assert (Util.write_text script script_text = Ok ());
              Unix.chmod script 0o755;
              let requested = ref false in
              let result =
                Process.run
                  ~on_stdout:(fun chunk ->
                    if not !requested then (
                      requested := true;
                      Cancel.request_cancel ());
                    ignore chunk)
                  [script]
              in
              Fun.protect
                ~finally:(fun () ->
                  Cancel.reset_cancel ();
                  let kill_pid_file path =
                    match Util.read_text path with
                    | Ok text when String.trim text <> "" ->
                      (try Unix.kill (int_of_string (String.trim text)) Sys.sigkill
                       with Unix.Unix_error _ -> ())
                    | _ -> ()
                  in
                  kill_pid_file parent_pid_path;
                  kill_pid_file late_pid_path)
                (fun () ->
                  assert !requested;
                  assert (result = Error Cancel.cancellation_message);
                  let parent_pid = read_pid parent_pid_path in
                  let late_pid = wait_for_pid late_pid_path in
                  assert (not (process_is_live parent_pid));
                  assert (not (process_is_live late_pid))))))

let () =
  test_empty_argv ();
  test_exit_status_and_redirects ();
  test_stdin_file_is_not_truncated ();
  test_default_stdin_is_dev_null ();
  test_signal_status_matches_sys_command ();
  test_on_stdout_delivers_and_conflict ();
  test_exclude_env_without_overrides ();
  test_missing_executable ();
  test_cancel_kills_child_tree ();
  test_cancel_kills_late_descendant ();
  print_endline "test_process: ok"
