module Config = Boilerplate.Config
module Validation = Boilerplate.Validation

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-validation-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    f

let script directory name body =
  let path = Filename.concat directory name in
  write path ("#!/bin/sh\n" ^ body);
  Unix.chmod path 0o755;
  path

let rule ?(stdin = false) ?(block = true) ?(timeout_seconds = 30) extensions command =
  `Assoc
    [ "stdin", `Bool stdin;
      "block", `Bool block;
      "timeout_seconds", `Int timeout_seconds;
      "extensions", `List (List.map (fun value -> `String value) extensions);
      "command", `List (List.map (fun value -> `String value) command) ]

let with_rules rules f =
  let json =
    `Assoc (List.map (fun (name, value) -> name, value) rules)
    |> Yojson.Basic.to_string
  in
  with_env "BOILERPLATE_VALIDATION" (Some json) f

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let test_parse_defaults_and_normalized_encode () =
  let json =
    `Assoc
      [ "lint",
        `Assoc
          [ "extensions", `List [ `String ".txt" ];
            "command", `List [ `String "/bin/true"; `String "{file}" ] ] ]
  in
  let rules = ok (Validation.parse_json json) in
  assert (List.length rules = 1);
  let rule = List.hd rules in
  assert (rule.Validation.name = "lint");
  assert (not rule.Validation.stdin);
  assert rule.Validation.block;
  assert (rule.Validation.timeout_seconds = 30);
  let encoded = ok (Validation.encode rules) |> Yojson.Basic.to_string in
  let encoded_json = Yojson.Basic.from_string encoded in
  let fields =
    match encoded_json with
    | `Assoc [ "lint", `Assoc fields ] -> fields
    | _ -> failwith "normalized validation JSON has the wrong shape"
  in
  assert (List.assoc "stdin" fields = `Bool false);
  assert (List.assoc "block" fields = `Bool true);
  assert (List.assoc "timeout_seconds" fields = `Int 30);
  let normalized = ok (Validation.parse_json encoded_json) in
  assert (List.length normalized = 1);
  assert ((List.hd normalized).Validation.timeout_seconds = 30)

let test_parse_rejects_invalid_rules_without_echoing_commands () =
  let secret = "command-value-must-not-appear" in
  let valid_command = [ `String secret; `String "{file}" ] in
  let valid_extensions = `List [ `String ".txt" ] in
  let cases =
    [ "unknown key",
      `Assoc
        [ "lint",
          `Assoc
            [ "extensions", valid_extensions; "command", `List valid_command;
              "extra", `Bool true ] ],
      "unknown key";
      "duplicate key",
      `Assoc
        [ "lint",
          `Assoc
            [ "extensions", valid_extensions; "extensions", valid_extensions;
              "command", `List valid_command ] ],
      "duplicate key";
      "duplicate rule",
      `Assoc
        [ "lint", `Assoc [ "extensions", valid_extensions; "command", `List valid_command ];
          "lint", `Assoc [ "extensions", valid_extensions; "command", `List valid_command ] ],
      "duplicate validation rule";
      "invalid name",
      `Assoc
        [ "Bad_Name",
          `Assoc [ "extensions", valid_extensions; "command", `List valid_command ] ],
      "invalid validation rule name";
      "wrong boolean",
      `Assoc
        [ "lint",
          `Assoc
            [ "stdin", `String "yes"; "extensions", valid_extensions;
              "command", `List valid_command ] ],
      "must be a boolean";
      "non-positive timeout",
      `Assoc
        [ "lint",
          `Assoc
            [ "timeout_seconds", `Int 0; "extensions", valid_extensions;
              "command", `List valid_command ] ],
      "positive integer";
      "empty extensions",
      `Assoc
        [ "lint", `Assoc [ "extensions", `List []; "command", `List valid_command ] ],
      "must not be empty";
      "extension without dot",
      `Assoc
        [ "lint",
          `Assoc [ "extensions", `List [ `String "txt" ]; "command", `List valid_command ] ],
      "must start with '.'";
      "extension with slash",
      `Assoc
        [ "lint",
          `Assoc
            [ "extensions", `List [ `String ".txt/other" ];
              "command", `List valid_command ] ],
      "must not contain a slash";
      "empty command",
      `Assoc
        [ "lint", `Assoc [ "extensions", valid_extensions; "command", `List [] ] ],
      "command must not be empty";
      "empty executable",
      `Assoc
        [ "lint",
          `Assoc
            [ "extensions", valid_extensions;
              "command", `List [ `String "  "; `String "{file}" ] ] ],
      "executable must not be empty";
      "missing placeholder",
      `Assoc
        [ "lint",
          `Assoc [ "extensions", valid_extensions; "command", `List [ `String secret ] ] ],
      "requires a {file} placeholder" ]
  in
  List.iter
    (fun (label, json, fragment) ->
      match Validation.parse_json json with
      | Error error ->
        assert (contains error fragment);
        assert (not (contains error secret))
      | Ok _ -> failwith ("accepted invalid rule: " ^ label))
    cases

let test_env_errors_and_empty () =
  (* This runtime has no unsetenv. Empty is covered here; Config.apply child
     processes cover genuine absence with environment_without. *)
  with_env "BOILERPLATE_VALIDATION" (Some "") (fun () ->
      assert (Validation.env () = Ok []));
  with_env "BOILERPLATE_VALIDATION" (Some "not json") (fun () ->
      expect_error "invalid BOILERPLATE_VALIDATION: malformed JSON" (Validation.env ()));
  with_env "BOILERPLATE_VALIDATION" (Some "[]") (fun () ->
      expect_error "must be a JSON object" (Validation.env ()));
  let duplicate =
    "{\"lint\":{\"extensions\":[\".txt\"],\"command\":[\"/bin/true\",\"{file}\"]},\"lint\":{\"extensions\":[\".txt\"],\"command\":[\"/bin/true\",\"{file}\"]}}"
  in
  with_env "BOILERPLATE_VALIDATION" (Some duplicate) (fun () ->
      expect_error "duplicate validation rule" (Validation.env ()))

let test_env_tilde_expansion () =
  with_temp_dir (fun directory ->
      let home = Filename.concat directory "home" in
      Unix.mkdir home 0o755;
      let json =
        `Assoc
          [ "lint",
            `Assoc
              [ "extensions", `List [ `String ".txt" ];
                "command", `List [ `String "~/bin/check"; `String "{file}" ] ] ]
        |> Yojson.Basic.to_string
      in
      with_env "HOME" (Some home) (fun () ->
          with_env "BOILERPLATE_VALIDATION" (Some json) (fun () ->
              let rules = ok (Validation.env ()) in
              assert
                ((List.hd rules).Validation.command
                = [ home ^ "/bin/check"; "{file}" ])));
      with_env "HOME" (Some "") (fun () ->
          with_env "BOILERPLATE_VALIDATION" (Some json) (fun () ->
              expect_error "~ requires HOME" (Validation.env ()))))

let test_file_placeholder_and_extension () =
  with_temp_dir (fun directory ->
      let validator =
        script directory "check-file.sh"
          "[ \"$#\" -eq 2 ] || exit 10\n[ \"$1\" = \"$2\" ] || exit 11\ncase \"$1\" in *.txt) ;; *) exit 12;; esac\ngrep -q 'proposed content' \"$1\"\n"
      in
      with_rules
        [ "check", rule [ ".txt" ] [ validator; "{file}"; "{file}" ] ]
        (fun () ->
          match
            Validation.validate_content ~path:"note.txt" ~content:"proposed content"
          with
          | Ok [] -> ()
          | Ok warnings -> failwith ("unexpected warnings: " ^ String.concat ";" warnings)
          | Error error -> failwith error))

let test_stdin_reads_temporary_path () =
  with_temp_dir (fun directory ->
      let validator =
        script directory "check-stdin.sh"
          "grep -q 'stdin proposed'\n"
      in
      with_rules
        [ "stdin", rule ~stdin:true [ ".md" ] [ validator ] ]
        (fun () ->
          match
            Validation.validate_content ~path:"note.md" ~content:"stdin proposed"
          with
          | Ok [] -> ()
          | Ok warnings -> failwith ("unexpected warnings: " ^ String.concat ";" warnings)
          | Error error -> failwith error))

let test_blocking_failure_and_nonblocking_warning () =
  with_temp_dir (fun directory ->
      let validator = script directory "reject.sh" "printf 'rejected\\n' >&2\nexit 7\n" in
      with_rules
        [ "block", rule [ ".txt" ] [ validator; "{file}" ] ]
        (fun () ->
          expect_error "validation block failed: rejected"
            (Validation.validate_content ~path:"note.txt" ~content:"bad"));
      with_rules
        [ "warn", rule ~block:false [ ".txt" ] [ validator; "{file}" ] ]
        (fun () ->
          match
            Validation.validate_content ~path:"note.txt" ~content:"bad"
          with
          | Ok [ warning ] -> assert (contains warning "validation warning warn: rejected")
          | Ok warnings -> failwith ("unexpected warnings: " ^ String.concat ";" warnings)
          | Error error -> failwith error))

let test_unmatched_extension_skips_missing_executable () =
  with_temp_dir (fun directory ->
      let missing = Filename.concat directory "missing-validator" in
      with_rules
        [ "missing", rule ~block:false [ ".txt" ] [ missing; "{file}" ] ]
        (fun () ->
          assert (Validation.validate_content ~path:"note.md" ~content:"ok" = Ok []);
          expect_error "validation missing failed: could not launch validator"
            (Validation.validate_content ~path:"note.txt" ~content:"bad")))

let test_unrunnable_executable_fails_closed () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "not-an-executable" in
      write path "not an executable format\n";
      Unix.chmod path 0o755;
      with_rules
        [ "bad", rule ~block:false [ ".txt" ] [ path; "{file}" ] ]
        (fun () ->
          expect_error "validation bad failed: could not launch validator"
            (Validation.validate_content ~path:"note.txt" ~content:"bad")))

let test_nonblocking_launch_status_is_error () =
  with_temp_dir (fun directory ->
      let validator = script directory "launch-status.sh" "exit 125\n" in
      with_rules
        [ "launch", rule ~block:false [ ".txt" ] [ validator; "{file}" ] ]
        (fun () ->
          expect_error "validation launch failed: could not launch validator (exit status 125)"
            (Validation.validate_content ~path:"note.txt" ~content:"bad")))

let test_rules_run_in_name_order () =
  with_temp_dir (fun directory ->
      let log = Filename.concat directory "order.log" in
      let validator =
        script directory "record.sh"
          "printf '%s\\n' \"$2\" >> \"$1\"\nexit 1\n"
      in
      with_rules
        [ "z-rule", rule ~block:false [ ".txt" ] [ validator; log; "z"; "{file}" ];
          "a-rule", rule ~block:false [ ".txt" ] [ validator; log; "a"; "{file}" ] ]
        (fun () ->
          match
            Validation.validate_content ~path:"note.txt" ~content:"bad"
          with
          | Ok [ first; second ] ->
            assert (contains first "validation warning a-rule");
            assert (contains second "validation warning z-rule");
            assert (read log = "a\nz\n")
          | Ok warnings -> failwith ("unexpected warnings: " ^ String.concat ";" warnings)
          | Error error -> failwith error))

let test_nonblocking_timeout_is_error () =
  with_temp_dir (fun directory ->
      let validator = script directory "slow.sh" "sleep 2\n" in
      with_rules
        [ "slow", rule ~block:false ~timeout_seconds:1 [ ".txt" ] [ validator; "{file}" ] ]
        (fun () ->
          expect_error "validation slow failed: validator timed out after 1 seconds"
            (Validation.validate_content ~path:"note.txt" ~content:"bad")))

let test_matched_suffix_and_temp_cleanup () =
  with_temp_dir (fun directory ->
      let log = Filename.concat directory "suffix.log" in
      let validator =
        script directory "record-suffix.sh"
          "printf '%s' \"$2\" > \"$1\"\ncase \"$2\" in *.tar.gz|*.env) exit 0;; *) exit 1;; esac\n"
      in
      with_rules
        [ "suffix", rule [ ".tar.gz"; ".env" ] [ validator; log; "{file}" ] ]
        (fun () ->
          List.iter
            (fun (path, suffix) ->
              assert (Validation.validate_content ~path ~content:"content" = Ok []);
              let temporary = read log in
              assert (Filename.check_suffix temporary suffix);
              assert (not (Sys.file_exists temporary)))
            [ "archive.tar.gz", ".tar.gz"; ".env", ".env" ]))

let test_empty_output_includes_exit_status () =
  with_temp_dir (fun directory ->
      let validator = script directory "silent.sh" "exit 7\n" in
      with_rules
        [ "silent", rule [ ".txt" ] [ validator; "{file}" ] ]
        (fun () ->
          expect_error "validator exited with status 7"
            (Validation.validate_content ~path:"note.txt" ~content:"bad")))

let test_utf8_truncation_preserves_character_boundary () =
  with_temp_dir (fun directory ->
      let payload =
        String.concat "" (List.init 3000 (fun _ -> "\240\159\152\128"))
      in
      let validator =
        script directory "utf8.sh" ("printf '" ^ payload ^ "'\nexit 1\n")
      in
      with_rules
        [ "utf8", rule [ ".txt" ] [ validator; "{file}" ] ]
        (fun () ->
          match
            Validation.validate_content ~path:"note.txt" ~content:"bad"
          with
          | Error error ->
            let prefix = "validation utf8 failed: " in
            assert (String.starts_with ~prefix error);
            let marker_index = String.rindex error '\n' in
            let output_length = marker_index - String.length prefix in
            assert (output_length > 0);
            assert (output_length mod 4 = 0);
            assert (contains error "[validation output truncated]")
          | Ok _ -> failwith "UTF-8 validator unexpectedly succeeded"))

let test_diagnostics_are_bounded () =
  with_temp_dir (fun directory ->
      let validator =
        script directory "noisy.sh"
          "/usr/bin/yes x | /usr/bin/head -c 9000\n/usr/bin/yes y | /usr/bin/head -c 9000 >&2\nexit 1\n"
      in
      with_rules
        [ "noisy", rule [ ".txt" ] [ validator; "{file}" ] ]
        (fun () ->
          match
            Validation.validate_content ~path:"note.txt" ~content:"bad"
          with
          | Error error ->
            assert (String.length error <= 17000);
            assert (contains error "[validation output truncated]")
          | Ok _ -> failwith "noisy validator unexpectedly succeeded"))

let () =
  test_parse_defaults_and_normalized_encode ();
  test_parse_rejects_invalid_rules_without_echoing_commands ();
  test_env_errors_and_empty ();
  test_env_tilde_expansion ();
  test_file_placeholder_and_extension ();
  test_stdin_reads_temporary_path ();
  test_blocking_failure_and_nonblocking_warning ();
  test_unmatched_extension_skips_missing_executable ();
  test_unrunnable_executable_fails_closed ();
  test_nonblocking_launch_status_is_error ();
  test_rules_run_in_name_order ();
  test_nonblocking_timeout_is_error ();
  test_matched_suffix_and_temp_cleanup ();
  test_empty_output_includes_exit_status ();
  test_utf8_truncation_preserves_character_boundary ();
  test_diagnostics_are_bounded ();
  print_endline "test_validation: ok"
