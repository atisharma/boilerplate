module Config = Boilerplate.Config
module Subagent_role = Boilerplate.Subagent_role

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
  let path = Filename.temp_file "boilerplate-role-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    f

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let empty_role name =
  { Subagent_role.name = name; profile = None; thinking = None; tools = None;
    system_prompt_file = None }

let test_parse_encode_normalization () =
  let json =
    `Assoc
      [ "reviewer",
        `Assoc
          [ "profile", `String "routine";
            "thinking", `String "high";
            "tools", `List [`String "read_file"; `String "shell"];
            "system_prompt_file", `String "prompts/reviewer.md" ] ]
  in
  let roles = ok (Subagent_role.parse_json json) in
  assert (List.length roles = 1);
  let role = List.hd roles in
  assert (role.Subagent_role.name = "reviewer");
  assert (role.Subagent_role.profile = Some "routine");
  assert (role.Subagent_role.thinking = Some "high");
  assert (role.Subagent_role.tools = Some ["read_file"; "shell"]);
  let encoded = ok (Subagent_role.encode roles) in
  (match encoded with
   | `Assoc ["reviewer", `Assoc fields] ->
     assert (List.assoc "profile" fields = `String "routine");
     assert (List.assoc "thinking" fields = `String "high");
     assert (List.assoc "tools" fields =
               `List [`String "read_file"; `String "shell"]);
     assert (List.assoc "system_prompt_file" fields =
               `String "prompts/reviewer.md")
   | _ -> failwith "encoded role has the wrong shape");
  let round_trip = ok (Subagent_role.parse_json encoded) in
  assert (List.length round_trip = 1);
  let minimal =
    ok
      (Subagent_role.parse_json
         (`Assoc ["minimal", `Assoc ["tools", `List []]]))
  in
  let minimal_json = ok (Subagent_role.encode minimal) in
  (match minimal_json with
   | `Assoc ["minimal", `Assoc fields] ->
     assert (List.assoc "profile" fields = `Null);
     assert (List.assoc "thinking" fields = `Null);
     assert (List.assoc "tools" fields = `List []);
     assert (List.assoc "system_prompt_file" fields = `Null)
   | _ -> failwith "minimal encoded role has the wrong shape");
  assert (ok (Subagent_role.parse_json minimal_json) = minimal)

let test_tilde_expansion_toml_and_env () =
  with_temp_dir (fun directory ->
      let home = Filename.concat directory "home" in
      Unix.mkdir home 0o755;
      let document =
        ok
          (Config.parse
             "[subagents.reviewer]\nsystem_prompt_file=\"~/prompts/reviewer.md\"\n")
      in
      with_env "HOME" (Some home) (fun () ->
          let mappings = ok (Config.mappings document) in
          let json = List.assoc "BOILERPLATE_SUBAGENTS" mappings in
          let roles = ok (Subagent_role.parse_env json) in
          assert
            ((List.hd roles).Subagent_role.system_prompt_file
            = Some (home ^ "/prompts/reviewer.md"));
          let env_json =
            `Assoc
              ["reviewer",
               `Assoc ["system_prompt_file", `String "~/prompts/env.md"]]
            |> Yojson.Basic.to_string
          in
          let roles = ok (Subagent_role.parse_env env_json) in
          assert
            ((List.hd roles).Subagent_role.system_prompt_file
            = Some (home ^ "/prompts/env.md")));
      with_env "HOME" (Some "") (fun () ->
          let env_json =
            `Assoc
              ["reviewer",
               `Assoc ["system_prompt_file", `String "~/prompts/reviewer.md"]]
            |> Yojson.Basic.to_string
          in
          expect_error "~ requires HOME" (Subagent_role.parse_env env_json)))

let test_strict_invalid_roles () =
  let secret = "Invalid_Value" in
  let cases =
    [ "unknown field",
      `Assoc ["reviewer", `Assoc ["profile", `String "routine"; secret, `Bool true]],
      "unknown key";
      "duplicate field",
      `Assoc
        ["reviewer",
         `Assoc ["profile", `String "routine"; "profile", `String "routine"]],
      "duplicate key";
      "duplicate role",
      `Assoc
        ["reviewer", `Assoc ["profile", `String "routine"];
         "reviewer", `Assoc ["thinking", `String "low"]],
      "duplicate subagent role";
      "invalid name",
      `Assoc ["Bad_Name", `Assoc ["profile", `String "routine"]],
      "invalid subagent role name";
      "invalid profile",
      `Assoc ["reviewer", `Assoc ["profile", `String secret]],
      "invalid profile";
      "invalid thinking",
      `Assoc ["reviewer", `Assoc ["thinking", `String secret]],
      "invalid thinking level";
      "wrong profile type",
      `Assoc ["reviewer", `Assoc ["profile", `Int 1]],
      "profile must be a string";
      "wrong thinking type",
      `Assoc ["reviewer", `Assoc ["thinking", `Bool true]],
      "thinking must be a string";
      "wrong tools type",
      `Assoc ["reviewer", `Assoc ["tools", `String "read_file"]],
      "tools must be an array";
      "wrong tools entry type",
      `Assoc ["reviewer", `Assoc ["tools", `List [`Int 1]]],
      "tools must be an array";
      "empty tool",
      `Assoc ["reviewer", `Assoc ["tools", `List [`String ""]]],
      "tools entries must not be empty";
      "NUL tool",
      `Assoc ["reviewer", `Assoc ["tools", `List [`String "read\000file"]]],
      "tools entries must not contain a NUL byte";
      "empty prompt path",
      `Assoc ["reviewer", `Assoc ["system_prompt_file", `String ""]],
      "system_prompt_file must not be empty";
      "wrong prompt path type",
      `Assoc ["reviewer", `Assoc ["system_prompt_file", `Int 1]],
      "system_prompt_file must be a string";
      "NUL prompt path",
      `Assoc ["reviewer", `Assoc ["system_prompt_file", `String "bad\000path"]],
      "system_prompt_file must not contain a NUL byte";
      "empty role",
      `Assoc ["reviewer", `Assoc []],
      "at least one field";
      "null-only role",
      `Assoc ["reviewer", `Assoc ["profile", `Null]],
      "at least one field" ]
  in
  List.iter
    (fun (label, json, fragment) ->
      match Subagent_role.parse_json json with
      | Error error ->
        assert (contains error fragment);
        assert (not (contains error secret));
        if label = "duplicate field" then assert (not (contains error "profile"))
      | Ok _ -> failwith ("accepted invalid role: " ^ label))
    cases;
  expect_error "must contain a JSON object" (Subagent_role.parse_json (`List []));
  let malformed = "{\"reviewer\":{\"profile\":\"" ^ secret ^ "\"}" in
  with_env "BOILERPLATE_SUBAGENTS" (Some malformed) (fun () ->
      match Subagent_role.env () with
      | Error error ->
        assert (contains error "malformed JSON");
        assert (not (contains error secret))
      | Ok _ -> failwith "malformed role environment was accepted")

let test_find_and_env_empty () =
  with_env "BOILERPLATE_SUBAGENTS" (Some "") (fun () ->
      assert (Subagent_role.env () = Ok []));
  let json =
    `Assoc ["reviewer", `Assoc ["profile", `String "routine"]]
    |> Yojson.Basic.to_string
  in
  with_env "BOILERPLATE_SUBAGENTS" (Some json) (fun () ->
      assert ((ok (Subagent_role.find ~name:"reviewer")).Subagent_role.name = "reviewer");
      expect_error "unknown subagent role" (Subagent_role.find ~name:"missing"));
  expect_error "invalid subagent role name" (Subagent_role.find ~name:"Bad_Name")

let json_field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let test_all_and_to_json () =
  let json =
    `Assoc
      ["scout", `Assoc ["profile", `String "light"; "tools", `List [`String "read_file"]];
       "bare", `Assoc ["tools", `List []];
       "prompted", `Assoc ["system_prompt_file", `String "/tmp/prompt.md"]]
    |> Yojson.Basic.to_string
  in
  with_env "BOILERPLATE_SUBAGENTS" (Some json) (fun () ->
      let roles = ok (Subagent_role.all ()) in
      assert (List.map (fun role -> role.Subagent_role.name) roles
              = ["scout"; "bare"; "prompted"]);
      let scout_json = Subagent_role.to_json (List.hd roles) in
      assert (json_field "name" scout_json = Some (`String "scout"));
      assert (json_field "profile" scout_json = Some (`String "light"));
      assert (json_field "system_prompt_file" scout_json = Some (`Bool false));
      let bare_json = Subagent_role.to_json (List.nth roles 1) in
      assert (json_field "tools" bare_json = Some (`List []));
      let prompted_json = Subagent_role.to_json (List.nth roles 2) in
      assert (json_field "system_prompt_file" prompted_json = Some (`Bool true));
      assert (json_field "tools" prompted_json = Some `Null);
      assert (json_field "profile" prompted_json = Some `Null);
      expect_error "malformed JSON"
        (with_env "BOILERPLATE_SUBAGENTS" (Some "{") (fun () -> Subagent_role.all ())) )

let with_cwd directory f =
  let previous = Sys.getcwd () in
  Unix.chdir directory;
  Fun.protect
    ~finally:(fun () -> Unix.chdir previous)
    (fun () -> f ())

let test_load_prompt () =
  with_temp_dir (fun directory ->
      let prompt = Filename.concat directory "prompt.md" in
      write prompt "---\nname: raw\n---\nrole marker\n";
      let role =
        { (empty_role "reviewer") with system_prompt_file = Some prompt }
      in
      (match ok (Subagent_role.load_prompt role) with
       | Some text ->
         assert (contains text "---\nname: raw");
         assert (contains text "role marker")
       | None -> failwith "role prompt was not loaded");
      let relative =
        { (empty_role "reviewer") with system_prompt_file = Some "prompt.md" }
      in
      with_cwd directory (fun () ->
          assert (ok (Subagent_role.load_prompt relative) <> None));
      let missing_path = Filename.concat directory "missing.md" in
      let missing =
        { (empty_role "reviewer") with system_prompt_file = Some missing_path }
      in
      expect_error "missing" (Subagent_role.load_prompt missing);
      let empty_path = Filename.concat directory "empty.md" in
      write empty_path "";
      let empty =
        { (empty_role "reviewer") with system_prompt_file = Some empty_path }
      in
      expect_error "empty" (Subagent_role.load_prompt empty);
      let whitespace_path = Filename.concat directory "whitespace.md" in
      write whitespace_path " \n\t";
      let whitespace =
        { (empty_role "reviewer") with system_prompt_file = Some whitespace_path }
      in
      expect_error "whitespace-only" (Subagent_role.load_prompt whitespace);
      let non_regular =
        { (empty_role "reviewer") with system_prompt_file = Some directory }
      in
      expect_error "regular" (Subagent_role.load_prompt non_regular);
      let fifo_path = Filename.concat directory "prompt.fifo" in
      Unix.mkfifo fifo_path 0o600;
      let fifo =
        { (empty_role "reviewer") with system_prompt_file = Some fifo_path }
      in
      expect_error "regular" (Subagent_role.load_prompt fifo);
      let exact_path = Filename.concat directory "exact.md" in
      write exact_path (String.make (1024 * 1024) 'x');
      let exact =
        { (empty_role "reviewer") with system_prompt_file = Some exact_path }
      in
      (match ok (Subagent_role.load_prompt exact) with
       | Some text -> assert (String.length text = 1024 * 1024)
       | None -> failwith "exact-size role prompt was not loaded");
      let oversized_path = Filename.concat directory "oversized.md" in
      write oversized_path (String.make (1024 * 1024 + 1) 'x');
      let oversized =
        { (empty_role "reviewer") with system_prompt_file = Some oversized_path }
      in
      expect_error "1 MiB" (Subagent_role.load_prompt oversized);
      assert (ok (Subagent_role.load_prompt (empty_role "reviewer")) = None))

let () =
  test_parse_encode_normalization ();
  test_tilde_expansion_toml_and_env ();
  test_strict_invalid_roles ();
  test_find_and_env_empty ();
  test_all_and_to_json ();
  test_load_prompt ();
  print_endline "test_subagent_role: ok"
