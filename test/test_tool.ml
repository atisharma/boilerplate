module Tool = Boilerplate.Tool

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
  let path = Filename.temp_file "boilerplate-tool" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let with_fake_sandbox f =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      f directory)

let execute_shell directory command =
  ok
    (Tool.execute ~session_dir:directory ~id:"demo"
       ~argv:["/bin/sh"; "-c"; command])

let test_execute_captures_output_and_status () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      let output = ok (Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/sh"; "-c"; "printf hello"]) in
      assert (output.Tool.stdout = "hello");
      assert (output.Tool.exit_code = 0);
      assert (not output.Tool.truncated);
      let output =
        ok (Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/sh"; "-c"; "printf error >&2; exit 3"])
      in
      assert (output.Tool.exit_code = 3);
      assert (output.Tool.stderr = "error");
      assert (not output.Tool.truncated))

let test_execute_output_limit () =
  with_fake_sandbox (fun directory ->
      let limit = Tool.max_output_bytes in
      let marker = "\n[output truncated]" in
      let at_limit =
        execute_shell directory (Printf.sprintf "head -c %d /dev/zero" limit)
      in
      assert (at_limit.Tool.exit_code = 0);
      assert (String.length at_limit.Tool.stdout = limit);
      assert (not at_limit.Tool.truncated);
      let over_limit =
        execute_shell directory (Printf.sprintf "head -c %d /dev/zero" (limit + 1))
      in
      assert (over_limit.Tool.exit_code = 0);
      assert (over_limit.Tool.truncated);
      assert (String.length over_limit.Tool.stdout = limit);
      assert
        (String.sub over_limit.Tool.stdout (limit - String.length marker)
           (String.length marker) = marker))

let test_execute_stderr_overflow () =
  with_fake_sandbox (fun directory ->
      let limit = Tool.max_output_bytes in
      let marker = "\n[output truncated]" in
      let output =
        execute_shell directory
          (Printf.sprintf "head -c %d /dev/zero >&2" (limit + 1))
      in
      assert (output.Tool.exit_code = 0);
      assert (output.Tool.stdout = "");
      assert (output.Tool.truncated);
      assert (String.length output.Tool.stderr = limit);
      assert
        (String.sub output.Tool.stderr (limit - String.length marker)
           (String.length marker) = marker))

let test_execute_overflow_preserves_nonzero_status () =
  with_fake_sandbox (fun directory ->
      let output =
        execute_shell directory
          (Printf.sprintf "head -c %d /dev/zero; exit 7"
             (Tool.max_output_bytes + 1))
      in
      assert (output.Tool.exit_code = 7);
      assert (output.Tool.truncated))

let test_execute_preserves_signal_status () =
  with_fake_sandbox (fun directory ->
      let output = execute_shell directory "kill -TERM $$" in
      assert (output.Tool.exit_code = 255))

let test_execute_preserves_timeout_status () =
  with_fake_sandbox (fun directory ->
      Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" "1";
      Fun.protect
        ~finally:(fun () -> Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" "10")
        (fun () ->
          let output = execute_shell directory "sleep 2" in
          assert (output.Tool.exit_code = 124)))

let test_execute_timeout_override () =
  with_fake_sandbox (fun directory ->
      let previous = Sys.getenv_opt "BOILERPLATE_TOOL_TIMEOUT" in
      Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" "5";
      Fun.protect
        ~finally:(fun () ->
          Unix.putenv "BOILERPLATE_TOOL_TIMEOUT"
            (match previous with Some value -> value | None -> ""))
        (fun () ->
          let output =
            ok
              (Tool.execute_with_timeout ~timeout_seconds:1
                 ~session_dir:directory ~id:"demo"
                 ~argv:["/bin/sh"; "-c"; "sleep 2"])
          in
          assert (output.Tool.exit_code = 124);
          assert
            (match
               Tool.execute_with_timeout ~timeout_seconds:0
                 ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]
             with
             | Error error ->
               error = "timeout_seconds must be a positive integer"
             | Ok _ -> false)))

let test_execute_utf8_boundary () =
  with_fake_sandbox (fun directory ->
      let marker = "\n[output truncated]" in
      let prefix_length = Tool.max_output_bytes - String.length marker in
      let payload =
        String.make (prefix_length - 1) 'a' ^ "\xC3\xA9"
        ^ String.make (String.length marker + 10) 'b'
      in
      let path = Filename.concat directory "utf8-payload" in
      write path payload;
      let output =
        ok
          (Tool.execute ~session_dir:directory ~id:"demo"
             ~argv:["/bin/cat"; "--"; path])
      in
      assert (output.Tool.truncated);
      assert (String.length output.Tool.stdout <= Tool.max_output_bytes);
      assert (output.Tool.stdout = String.make (prefix_length - 1) 'a' ^ marker))

let test_execute_drains_oversize_output () =
  with_fake_sandbox (fun directory ->
      let output =
        execute_shell directory
          (Printf.sprintf "head -c %d /dev/zero" (2 * Tool.max_output_bytes))
      in
      assert (output.Tool.exit_code = 0);
      assert (output.Tool.truncated);
      assert (String.length output.Tool.stdout <= Tool.max_output_bytes))

let test_sandbox_path_must_be_absolute () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" "sandbox.sh";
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
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      expect_error "no command supplied"
        (Tool.execute ~session_dir:directory ~id:"demo" ~argv:[]);
      expect_error (Unix.error_message Unix.ENOENT)
        (Tool.execute ~session_dir:(Filename.concat directory "nope") ~id:"demo"
           ~argv:["/bin/true"]);
      expect_error "is not runnable"
        (let plain = Filename.concat directory "plain" in
         write plain "#!/bin/sh\nexec \"$@\"\n";
         Unix.chmod plain 0o644;
         Unix.putenv "BOILERPLATE_SANDBOX" plain;
         Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]);
      expect_error "must resolve to a regular executable file"
        (Unix.putenv "BOILERPLATE_SANDBOX" workspace;
         Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]);
      expect_error "workspace escapes the session directory"
        (Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
         Unix.rmdir workspace;
         Unix.symlink "/" workspace;
         Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]);
      Sys.remove workspace)

let test_execute_timeout_validation () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      List.iter
        (fun value ->
          Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" value;
          expect_error "BOILERPLATE_TOOL_TIMEOUT must be a positive integer"
            (Tool.execute ~session_dir:directory ~id:"demo" ~argv:["/bin/true"]))
        ["abc"; "0"; "-1"];
      Unix.putenv "BOILERPLATE_TOOL_TIMEOUT" "10")

let read_all channel =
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

let test_cli_shell_uses_bash () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox
        "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      let previous = Sys.getenv_opt "BOILERPLATE_SANDBOX" in
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      Fun.protect
        ~finally:(fun () ->
          match previous with
          | Some value -> Unix.putenv "BOILERPLATE_SANDBOX" value
          | None -> Unix.putenv "BOILERPLATE_SANDBOX" "")
        (fun () ->
          let exe =
            Unix.realpath
              (Filename.concat (Filename.dirname Sys.executable_name)
                 "../bin/main.exe")
          in
          let arguments =
            [| exe; "--session-dir"; directory; "shell"; "demo";
               "printf '%s;' \"${BASH_ENV-unset}\"; [[ 1 == 1 ]] && printf bash-cli" |]
          in
          let env =
            Array.to_list (Unix.environment ())
            |> List.filter (fun entry ->
                   not (String.starts_with ~prefix:"BASH_ENV=" entry))
            |> fun entries ->
            Array.of_list (entries @ [ "BASH_ENV=/nonexistent/bash-env" ])
          in
          let output, input, errors =
            Unix.open_process_args_full exe arguments env
          in
          close_out input;
          let stdout = read_all output in
          let stderr = read_all errors in
          let status = Unix.close_process_full (output, input, errors) in
          assert (stdout = "unset;bash-cli");
          assert (stderr = "");
          assert (match status with Unix.WEXITED 0 -> true | _ -> false)))

let test_execute_sandbox_unset_via_child () =
  (* Tool.execute reads BOILERPLATE_SANDBOX from the process environment;
     run main.exe shell with the variable filtered out of the child env. *)
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let env =
        List.filter
          (fun entry -> not (String.starts_with ~prefix:"BOILERPLATE_SANDBOX=" entry))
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
        (let fragment = "BOILERPLATE_SANDBOX is not set" in
         let rec loop index =
           index + String.length fragment <= String.length errors
           && (String.sub errors index (String.length fragment) = fragment
               || loop (index + 1))
         in
         loop 0))

let () =
  test_execute_captures_output_and_status ();
  test_execute_output_limit ();
  test_execute_stderr_overflow ();
  test_execute_overflow_preserves_nonzero_status ();
  test_execute_preserves_signal_status ();
  test_execute_preserves_timeout_status ();
  test_execute_timeout_override ();
  test_execute_utf8_boundary ();
  test_execute_drains_oversize_output ();
  test_sandbox_path_must_be_absolute ();
  test_execute_validation ();
  test_execute_timeout_validation ();
  test_cli_shell_uses_bash ();
  Test_support.run_isolated test_execute_sandbox_unset_via_child;
  print_endline "test_tool: ok"
