module Tools = Ocaml_agent.Tools
module Model = Ocaml_agent.Model
module Tool = Ocaml_agent.Tool

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-tools" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let call name arguments = { Model.id = "call"; name; arguments }

let test_file_tools () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      let write_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "write_file"
                   (`Assoc ["path", `String "note.txt"; "content", `String "hello world"]))
        |> ok
      in
      assert (write_result.Tool.exit_code = 0);
      assert (read (Filename.concat workspace "note.txt") = "hello world");
      let read_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String "note.txt"]))
        |> ok
      in
      assert (read_result.Tool.stdout = "hello world");
      let search_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "search_files" (`Assoc ["pattern", `String "hello"]))
        |> ok
      in
      assert (contains search_result.Tool.stdout "note.txt");
      match
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String "../secret"]))
      with
      | Error _ -> ()
      | Ok _ -> failwith "file-tool traversal was accepted")

let test_output_text () =
  let output ~stdout ~stderr ~exit_code =
    { Tool.stdout; stderr; exit_code }
  in
  assert (Tools.output_text (output ~stdout:"out" ~stderr:"" ~exit_code:0) = "out");
  assert (Tools.output_text (output ~stdout:"" ~stderr:"err" ~exit_code:0) = "err");
  assert (Tools.output_text (output ~stdout:"out" ~stderr:"err" ~exit_code:0)
          = "out\nerr");
  assert (Tools.output_text (output ~stdout:"" ~stderr:"" ~exit_code:7) = "[exit 7]");
  assert (Tools.output_text (output ~stdout:"out" ~stderr:"" ~exit_code:3)
          = "out\n[exit 3]")

let test_path_and_array_validation () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "OCAML_AGENT_SANDBOX" sandbox;
      let expect_error fragment result =
        match result with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("expected Error containing: " ^ fragment)
      in
      let read_file path =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String path]))
      in
      expect_error "tool path must be a non-empty relative path" (read_file "");
      expect_error "tool path must be a non-empty relative path" (read_file "/abs");
      expect_error "tool path contains traversal" (read_file "a/../b");
      expect_error "path must be a string"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "read_file" (`Assoc ["path", `Int 1])));
      (* Non-string elements and non-array JSON are rejected for urls. *)
      expect_error "expected an array of strings"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "[1,2]"])));
      expect_error "expected an array of strings"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "{}"])));
      expect_error "Invalid token"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "not json"]))))

let test_web_search_schema () =
  let schema = Yojson.Basic.to_string Tools.web_search_schema in
  assert (contains schema "queries");
  assert (contains schema "array");
  assert (contains schema "numResults");
  assert (contains schema "minimum");
  assert (contains schema "maximum");
  assert (contains schema "20");
  assert (contains schema "provider");
  assert (contains (Yojson.Basic.to_string Tools.fetch_content_schema) "urls");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "includeContent");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "domainFilter");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "recencyFilter")

let () =
  test_output_text ();
  test_path_and_array_validation ();
  test_file_tools ();
  test_web_search_schema ();
  print_endline "test_tools: ok"
