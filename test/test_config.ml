module Config = Ocaml_agent.Config
module Model_profile = Ocaml_agent.Model_profile
module Terminal_style = Ocaml_agent.Terminal_style
module Subagent_depth = Ocaml_agent.Subagent_depth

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

let config_env_names =
  [ "OCAML_AGENT_CONFIG"; "OCAML_AGENT_SESSION_DIR";
    "OCAML_AGENT_PROJECT_DIR"; "OCAML_AGENT_PROJECT_READ_ONLY";
    "OCAML_AGENT_PROJECT_DEFAULT";
    "OCAML_AGENT_MAX_TURNS";
    "OCAML_AGENT_AUTO_COMPACT"; "OCAML_AGENT_AUTO_COMPACT_PERCENT";
    "OCAML_AGENT_AUTO_COMPACT_KEEP_USER_TURNS";
    "OCAML_AGENT_SYSTEM_PROMPT_FILE"; "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE";
    "OCAML_AGENT_CONTEXT_DIR";
    "OCAML_AGENT_MODELS"; "OCAML_AGENT_MODEL"; "OCAML_AGENT_PROFILE";
    "OCAML_AGENT_PROFILES";
    "OCAML_AGENT_MODEL_CONNECT_TIMEOUT"; "OCAML_AGENT_MODEL_TIMEOUT";
    "OCAML_AGENT_SANDBOX"; "OCAML_AGENT_TOOL_TIMEOUT";
    "OCAML_AGENT_SANDBOX_READ_ONLY_MOUNTS";
    "OCAML_AGENT_SANDBOX_READ_WRITE_MOUNTS";
    "OCAML_AGENT_SANDBOX_PATH_PREPEND";
    "OCAML_AGENT_SEARCH_URL"; "OCAML_AGENT_SEARCH_CACHE"; "SEARCH_STATS_PATH";
    "OCAML_AGENT_SEARCH_COMMAND"; "OCAML_AGENT_SEARCH_COMMAND_TIMEOUT";
    "KAGI_API_KEY"; "MOJEEK_API_KEY";
    "OCAML_AGENT_RERANK_URL"; "OCAML_AGENT_RERANK_MODEL";
    "OCAML_AGENT_RERANK_API_KEY"; "OCAML_AGENT_RERANK_FORMAT";
    "OCAML_AGENT_RERANK_TIMEOUT"; "CURL";
    "PAGER"; "OCAML_AGENT_SKILLS"; "OCAML_AGENT_MEMORY";
    "OCAML_AGENT_SUBAGENT_TIMEOUT"; "OCAML_AGENT_SUBAGENT_MAX_DEPTH";
    "OCAML_AGENT_SUBAGENT_DEPTH"; "OCAML_AGENT_SUBAGENT_LINEAGE";
    "OCAML_AGENT_BIN"; "OCAML_AGENT_COLOR";
    "OCAML_AGENT_INPUT_PROMPT"; "OCAML_AGENT_AGENT_PREFIX";
    "OCAML_AGENT_SHOW_THINKING" ]

let environment_without names =
  let prefixes = List.map (fun name -> name ^ "=") names in
  Array.to_list (Unix.environment ())
  |> List.filter (fun entry ->
         not (List.exists (fun prefix -> String.starts_with ~prefix entry) prefixes))
  |> Array.of_list

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "ocaml-agent-config-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let read_text path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let header_fields path =
  let channel = open_in_bin path in
  let line =
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> input_line channel)
  in
  match Yojson.Basic.from_string line with
  | `Assoc fields -> fields
  | _ -> failwith "session header is not an object"

let assert_header_project session_dir id expected_directory expected_read_only =
  let fields = header_fields (Filename.concat session_dir (id ^ ".jsonl")) in
  assert (List.assoc_opt "projectDir" fields = Some (`String expected_directory));
  assert
    (List.assoc_opt "projectReadOnly" fields = Some (`Bool expected_read_only))

let session_entry_id path =
  let channel = open_in_bin path in
  let line =
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        ignore (input_line channel);
        input_line channel)
  in
  match Yojson.Basic.from_string line with
  | `Assoc fields -> (
    match List.assoc_opt "id" fields with
    | Some (`String id) -> id
    | _ -> failwith "session entry has no id")
  | _ -> failwith "session entry is not an object"

let test_parse_valid () =
  let document =
    ok
      (Config.parse
         {|
# comment
[agent]
session_dir = "./sessions" # trailing comment
max_turns = 7

[search]
url = "http://127.0.0.1:9/search"
names = ['a', "b\n", 2, true, false]
dotted.key = "literal#hash"
|})
  in
  assert
    (List.assoc_opt "agent.session_dir" document = Some (Config.String "./sessions"));
  assert (List.assoc_opt "agent.max_turns" document = Some (Config.Integer 7));
  assert
    (List.assoc_opt "search.url" document
    = Some (Config.String "http://127.0.0.1:9/search"));
  assert
    (List.assoc_opt "search.names" document
    = Some
        (Config.Array
           [ Config.String "a"; Config.String "b\n"; Config.Integer 2;
             Config.Boolean true; Config.Boolean false ]));
  assert
    (List.assoc_opt "search.dotted.key" document
    = Some (Config.String "literal#hash"))

let expect_parse_error fragment text =
  match Config.parse text with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected parse error: " ^ fragment)

let test_parse_errors () =
  expect_parse_error "duplicate key" "[agent]\nsession_dir = 'a'\nsession_dir = 'b'\n";
  expect_parse_error "expected key = value" "[agent]\nnot-an-assignment\n";
  expect_parse_error "invalid value" "[agent]\nmax_turns = nope\n";
  expect_parse_error "unterminated string" "[agent]\nsession_dir = 'oops\n";
  expect_parse_error "expected ',' or ']'" "[search]\nnames = ['a' 'b']\n";
  expect_parse_error "trailing data" "[agent]\nmax_turns = 1 extra\n";
  expect_parse_error "malformed table" "[agent\n";
  expect_parse_error "duplicate table" "[agent]\n[agent]\n";
  expect_parse_error "invalid key" "[agent]\n\"quoted.key\" = 1\n"

let test_mappings () =
  let document =
    ok
      (Config.parse
         {|
[agent]
session_dir = "./sessions"
project_dir = "/tmp/project"
project_read_only = true
max_turns = 5
system_prompt_file = "./prompts/system.md"
append_system_prompt_file = "./prompts/append.md"
context_dir = "./prompts/context"
[models]
registry = "./models.json"
default = "provider/model"
profile = "routine"
connect_timeout_seconds = 2
timeout_seconds = 20
[sandbox]
wrapper = "./sandbox.sh"
tool_timeout_seconds = 10
read_only_mounts = ["/tmp/ro"]
read_write_mounts = ["/tmp/rw"]
path_prepend = ["/tmp/ro"]
[search]
url = "http://127.0.0.1:9/search"
cache_dir = "./cache"
stats_path = "./stats.jsonl"
command = ["generic-search", "--json", "{limit}", "{query}"]
command_timeout_seconds = 4
kagi_api_key = "kagi"
mojeek_api_key = "mojeek"
[rerank]
endpoint = "http://127.0.0.1:9/rerank"
endpoint_model = "local-reranker"
endpoint_api_key = "rerank-secret"
format = "deepinfra"
timeout_seconds = 6
[runtime]
curl = "./curl"
pager = "./pager"
[inputs]
skills = "./skills"
memory = "./memory"
[subagent]
timeout_seconds = 8
max_depth = 2
[rpc]
binary = "./ocaml-agent"
[terminal]
color = "always"
input_prompt = "you> "
agent_prefix = "agent> "
show_thinking = true
[profiles.routine]
provider = "ninfer-jupiter"
model = "nemochonk-nano"
thinking = "medium"
|})
  in
  let mappings = ok (Config.mappings document) in
  let check name expected =
    assert (List.assoc_opt name mappings = Some expected)
  in
  check "OCAML_AGENT_SESSION_DIR" "./sessions";
  check "OCAML_AGENT_PROJECT_DIR" "/tmp/project";
  check "OCAML_AGENT_PROJECT_READ_ONLY" "true";
  check "OCAML_AGENT_MAX_TURNS" "5";
  check "OCAML_AGENT_SYSTEM_PROMPT_FILE" "./prompts/system.md";
  check "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE" "./prompts/append.md";
  check "OCAML_AGENT_INPUT_PROMPT" "you> ";
  check "OCAML_AGENT_AGENT_PREFIX" "agent> ";
  check "OCAML_AGENT_SHOW_THINKING" "true";
  check "OCAML_AGENT_CONTEXT_DIR" "./prompts/context";
  check "OCAML_AGENT_MODELS" "./models.json";
  check "OCAML_AGENT_MODEL" "provider/model";
  check "OCAML_AGENT_PROFILE" "routine";
  let profiles_json = List.assoc "OCAML_AGENT_PROFILES" mappings in
  let profiles =
    ok (Model_profile.parse_json (Yojson.Basic.from_string profiles_json))
  in
  assert (List.length profiles = 1);
  let profile = List.hd profiles in
  assert (profile.Model_profile.name = "routine");
  assert (profile.Model_profile.provider = "ninfer-jupiter");
  assert (profile.Model_profile.model = "nemochonk-nano");
  assert (profile.Model_profile.thinking = "medium");
  check "OCAML_AGENT_MODEL_CONNECT_TIMEOUT" "2";
  check "OCAML_AGENT_MODEL_TIMEOUT" "20";
  check "OCAML_AGENT_SANDBOX" "./sandbox.sh";
  check "OCAML_AGENT_TOOL_TIMEOUT" "10";
  check "OCAML_AGENT_SANDBOX_READ_ONLY_MOUNTS" "[\"/tmp/ro\"]";
  check "OCAML_AGENT_SANDBOX_READ_WRITE_MOUNTS" "[\"/tmp/rw\"]";
  check "OCAML_AGENT_SANDBOX_PATH_PREPEND" "[\"/tmp/ro\"]";
  check "OCAML_AGENT_SEARCH_URL" "http://127.0.0.1:9/search";
  check "OCAML_AGENT_SEARCH_CACHE" "./cache";
  check "SEARCH_STATS_PATH" "./stats.jsonl";
  check "OCAML_AGENT_SEARCH_COMMAND"
    "[\"generic-search\",\"--json\",\"{limit}\",\"{query}\"]";
  check "OCAML_AGENT_SEARCH_COMMAND_TIMEOUT" "4";
  check "KAGI_API_KEY" "kagi";
  check "MOJEEK_API_KEY" "mojeek";
  check "OCAML_AGENT_RERANK_URL" "http://127.0.0.1:9/rerank";
  check "OCAML_AGENT_RERANK_MODEL" "local-reranker";
  check "OCAML_AGENT_RERANK_API_KEY" "rerank-secret";
  check "OCAML_AGENT_RERANK_FORMAT" "deepinfra";
  check "OCAML_AGENT_RERANK_TIMEOUT" "6";
  check "CURL" "./curl";
  check "PAGER" "./pager";
  check "OCAML_AGENT_SKILLS" "./skills";
  check "OCAML_AGENT_MEMORY" "./memory";
  check "OCAML_AGENT_SUBAGENT_TIMEOUT" "8";
  check "OCAML_AGENT_SUBAGENT_MAX_DEPTH" "2";
  check "OCAML_AGENT_BIN" "./ocaml-agent";
  check "OCAML_AGENT_COLOR" "always";
  assert
    (match Config.mappings [ ("unknown.key", Config.String "x") ] with
    | Error error -> contains error "unknown configuration key unknown.key"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("agent.project_read_only", Config.Boolean false) ] with
    | Ok mappings -> List.assoc_opt "OCAML_AGENT_PROJECT_READ_ONLY" mappings = Some "false"
    | Error _ -> false);
  assert
    (match Config.mappings [ ("agent.project_read_only", Config.String "true") ] with
    | Error error -> contains error "agent.project_read_only must be a boolean"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("agent.project_dir", Config.String " ") ] with
    | Error error -> contains error "agent.project_dir must not be empty"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("agent.max_turns", Config.String "7") ] with
    | Error error -> contains error "must be an integer"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("agent.max_turns", Config.Integer 0) ] with
    | Error error -> contains error "must be a positive integer"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("subagent.max_depth", Config.Integer 0) ] with
    | Error error -> contains error "subagent.max_depth must be a positive integer"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("subagent.max_depth", Config.String "2") ] with
    | Error error -> contains error "subagent.max_depth must be an integer"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("search.command", Config.Array []) ] with
    | Error error -> contains error "search.command must not be an empty array"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("search.command", Config.Array [Config.String ""]) ] with
    | Error error -> contains error "search.command executable must not be empty"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("search.command", Config.Array [Config.String "generic-search"; Config.Integer 1]) ] with
    | Error error -> contains error "search.command must be an array of strings"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("search.command_timeout_seconds", Config.Integer 0) ] with
    | Error error -> contains error "must be a positive integer"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("terminal.color", Config.String "off") ] with
    | Ok mappings -> List.assoc_opt "OCAML_AGENT_COLOR" mappings = Some "never"
    | Error _ -> false);
  assert
    (match Config.mappings [ ("rerank.format", Config.String "invalid") ] with
    | Error error -> contains error "rerank.format must be"
    | Ok _ -> false);
  assert
    (match
       Config.mappings
         [ ("sandbox.read_write_mounts",
            Config.Array [ Config.String "/tmp/extra" ]) ]
     with
     | Ok mappings ->
       List.assoc_opt "OCAML_AGENT_SANDBOX_READ_WRITE_MOUNTS" mappings
       = Some "[\"/tmp/extra\"]"
     | Error _ -> false);
  assert
    (match Config.mappings [ ("terminal.color", Config.String "sometimes") ] with
    | Error error -> contains error "must be auto, always, or never"
    | Ok _ -> false);
  let secret = "credential-value" in
  match Config.mappings [ ("search.kagi_api_key", Config.Array [Config.String secret]) ] with
  | Error error ->
    assert (contains error "search.kagi_api_key must be a string");
    assert (not (contains error secret))
  | Ok _ -> failwith "credential value with wrong type was accepted"

let test_auto_compact_mappings () =
  let document =
    ok
      (Config.parse
         "[agent]\nauto_compact = false\nauto_compact_percent = 72\nauto_compact_keep_user_turns = 0\n")
  in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "OCAML_AGENT_AUTO_COMPACT" mappings = Some "false");
  assert (List.assoc_opt "OCAML_AGENT_AUTO_COMPACT_PERCENT" mappings = Some "72");
  assert
    (List.assoc_opt "OCAML_AGENT_AUTO_COMPACT_KEEP_USER_TURNS" mappings = Some "0");
  let expect_error key value fragment =
    match Config.mappings [key, value] with
    | Error error -> assert (contains error fragment)
    | Ok _ -> failwith ("accepted invalid " ^ key)
  in
  expect_error "agent.auto_compact" (Config.String "false") "must be a boolean";
  expect_error "agent.auto_compact_percent" (Config.Integer 0)
    "between 1 and 99";
  expect_error "agent.auto_compact_percent" (Config.Integer 100)
    "between 1 and 99";
  expect_error "agent.auto_compact_percent" (Config.String "85")
    "must be an integer";
  expect_error "agent.auto_compact_keep_user_turns" (Config.Integer (-1))
    "non-negative integer";
  expect_error "agent.auto_compact_keep_user_turns" (Config.Boolean true)
    "must be an integer"

let test_profile_validation () =
  let expect_error fragment text =
    match Config.parse text with
    | Error error -> failwith ("unexpected parse error: " ^ error)
    | Ok document -> (
      match Config.mappings document with
      | Error error -> assert (contains error fragment)
      | Ok _ -> failwith ("expected configuration error: " ^ fragment))
  in
  expect_error "invalid profile name" "[profiles.Bad]\nprovider='p'\nmodel='m'\nthinking='off'\n";
  expect_error "unknown configuration key profiles.routine.extra"
    "[profiles.routine]\nprovider='p'\nmodel='m'\nthinking='off'\nextra=true\n";
  expect_error "profiles.routine.provider must be a string"
    "[profiles.routine]\nprovider=1\nmodel='m'\nthinking='off'\n";
  expect_error "missing field thinking" "[profiles.routine]\nprovider='p'\nmodel='m'\n";
  expect_error "unsupported thinking level"
    "[profiles.routine]\nprovider='p'\nmodel='m'\nthinking='HIGH'\n";
  (match Config.parse "[profiles.routine]\n" with
   | Error error -> assert (contains error "empty profile table")
   | Ok _ -> failwith "empty profile table was accepted");
  (match Config.parse "[profiles]\nprovider='p'\n" with
   | Error error -> assert (contains error "requires a name")
   | Ok _ -> failwith "unnamed profiles table was accepted");
  ()

let test_profile_name_config_boundaries () =
  let profile_document name =
    Printf.sprintf "[profiles.%s]\nprovider='p'\nmodel='m'\nthinking='off'\n" name
  in
  let expect_error fragment name =
    match Config.parse (profile_document name) with
    | Error error -> assert (contains error fragment)
    | Ok document -> (
      match Config.mappings document with
      | Error error -> assert (contains error fragment)
      | Ok _ -> failwith ("expected configuration error: " ^ fragment))
  in
  expect_error "invalid profile name" "under_score";
  expect_error "profile table must be" "dot.name";
  expect_error "invalid table name" "has space";
  expect_error "invalid profile name" (String.make 65 'a');
  let name = String.make 64 'a' in
  let document = ok (Config.parse (profile_document name)) in
  let mappings = ok (Config.mappings document) in
  let profiles_json = List.assoc "OCAML_AGENT_PROFILES" mappings in
  let profiles =
    ok (Model_profile.parse_json (Yojson.Basic.from_string profiles_json))
  in
  assert (List.length profiles = 1);
  assert ((List.hd profiles).Model_profile.name = name)

let run_executable executable arguments env =
  let argv = Array.of_list (executable :: arguments) in
  let stdout, stdin, stderr =
    Unix.open_process_args_full executable argv env
  in
  close_out stdin;
  let read_all channel =
    let buffer = Buffer.create 256 in
    (try
       while true do
         Buffer.add_string buffer (input_line channel);
         Buffer.add_char buffer '\n'
       done
     with End_of_file -> ());
    Buffer.contents buffer
  in
  let out = read_all stdout in
  let err = read_all stderr in
  let status = Unix.close_process_full (stdout, stdin, stderr) in
  status, out, err

let main_executable () =
  Unix.realpath
    (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")

let run_command arguments env =
  run_executable (main_executable ()) arguments env

let dump_config_env () =
  List.iter
    (fun name ->
      match Sys.getenv_opt name with
      | Some value -> Printf.printf "%s=%s\n" name value
      | None -> Printf.printf "%s=<unset>\n" name)
    config_env_names

let config_child path =
  match Config.apply ~path () with
  | Error error ->
    prerr_endline error;
    exit 1
  | Ok _ -> dump_config_env ()

let env_child () =
  match Config.apply () with
  | Error error ->
    prerr_endline error;
    exit 1
  | Ok _ -> dump_config_env ()

let run_test_child arguments env =
  run_executable (Unix.realpath Sys.executable_name) arguments env

let run_config_child path =
  run_test_child ["--config-child"; path] (environment_without config_env_names)

let run_env_child env = run_test_child ["--env-child"] env

let test_profile_apply () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "profiles.toml" in
      write path
        "[models]\nprofile='routine'\nregistry='models.json'\n[profiles.routine]\nprovider='p'\nmodel='m'\nthinking='low'\n";
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "OCAML_AGENT_PROFILE=routine");
      assert (contains out "OCAML_AGENT_PROFILES=");
      assert (contains out "\"routine\""))

let test_apply_and_cli () =
  (* The caller isolates this test because this OCaml runtime has no
     Unix.unsetenv. Restore present values; the child owns all other changes. *)
  with_temp_dir (fun directory ->
      let config_path = Filename.concat directory "agent.toml" in
      let sessions = Filename.concat directory "configured-sessions" in
      let skills = Filename.concat directory "skills" in
      Unix.mkdir skills 0o755;
      let skill = Filename.concat skills "demo" in
      Unix.mkdir skill 0o755;
      write (Filename.concat skill "SKILL.md") "skill text";
      write config_path
        (Printf.sprintf
           "[agent]\nsession_dir = %S\nmax_turns = 7\n[search]\ncommand = [\"config\"]\ncommand_timeout_seconds = 9\n[inputs]\nskills = %S\n"
           sessions (Filename.concat directory "skills"));
      let saved =
        List.map (fun name -> name, Sys.getenv_opt name) config_env_names
      in
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (fun (name, value) ->
              match value with
              | Some value -> Unix.putenv name value
              | None -> ())
            saved)
        (fun () ->
          List.iter (fun name -> Unix.putenv name "") config_env_names;
          Unix.putenv "OCAML_AGENT_MAX_TURNS" "99";
          Unix.putenv "OCAML_AGENT_SEARCH_COMMAND" "[\"env\",\"{query}\"]";
          ignore (ok (Config.apply ~path:config_path ()));
          assert (Sys.getenv_opt "OCAML_AGENT_CONFIG" = Some config_path);
          assert (Sys.getenv_opt "OCAML_AGENT_SESSION_DIR" = Some sessions);
          assert (Sys.getenv_opt "OCAML_AGENT_MAX_TURNS" = Some "99");
          assert
            (Sys.getenv_opt "OCAML_AGENT_SEARCH_COMMAND"
            = Some "[\"env\",\"{query}\"]");
          assert
            (Sys.getenv_opt "OCAML_AGENT_SEARCH_COMMAND_TIMEOUT" = Some "9");
          let clean_env = environment_without config_env_names in
          let status, out, err =
            run_command [ "--config"; config_path; "skills-list" ] clean_env
          in
          assert (status = Unix.WEXITED 0);
          assert (err = "");
          assert (contains out "demo");
          let status, _out, err =
            run_command [ "--config"; config_path; "new"; "config-demo" ] clean_env
          in
          assert (status = Unix.WEXITED 0);
          assert (err = "");
          assert
            (Sys.file_exists (Filename.concat sessions "config-demo.jsonl"))));
  with_temp_dir (fun directory ->
      let missing = Filename.concat directory "missing.toml" in
      assert
        (match Config.apply ~path:missing () with
        | Error error -> contains error "missing.toml"
        | Ok _ -> false))

let test_empty_mapped_values () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "empty.toml" in
      write path "[sandbox]\nwrapper = \"\"\n[rpc]\nbinary = \"\"\n";
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "OCAML_AGENT_SANDBOX=<unset>");
      assert (contains out "OCAML_AGENT_BIN=<unset>"))

let test_prompt_settings_apply () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "prompts.toml" in
      write path
        (Printf.sprintf
           "[agent]\nsystem_prompt_file = %S\nappend_system_prompt_file = %S\ncontext_dir = %S\n"
           (Filename.concat directory "system.md")
           (Filename.concat directory "append.md")
           (Filename.concat directory "context"));
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert
        (contains out
           ("OCAML_AGENT_SYSTEM_PROMPT_FILE="
           ^ Filename.concat directory "system.md"));
      assert
        (contains out
           ("OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE="
           ^ Filename.concat directory "append.md"));
      assert
        (contains out
           ("OCAML_AGENT_CONTEXT_DIR=" ^ Filename.concat directory "context")))

let test_prompt_env_overrides_toml () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "prompts.toml" in
      write path
        "[agent]\nsystem_prompt_file = \"toml-system.md\"\nappend_system_prompt_file = \"toml-append.md\"\ncontext_dir = \"toml-context\"\n";
      let env =
        Array.append (environment_without config_env_names)
          (Array.of_list
             [ "OCAML_AGENT_SYSTEM_PROMPT_FILE=env-system.md";
               "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE=env-append.md";
               "OCAML_AGENT_CONTEXT_DIR=env-context" ])
      in
      let status, out, err = run_test_child ["--config-child"; path] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "OCAML_AGENT_SYSTEM_PROMPT_FILE=env-system.md");
      assert (contains out "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE=env-append.md");
      assert (contains out "OCAML_AGENT_CONTEXT_DIR=env-context");
      assert (not (contains out "toml-system.md"));
      assert (not (contains out "toml-append.md"));
      assert (not (contains out "toml-context")))

let test_config_path_selection () =
  with_temp_dir (fun directory ->
      let xdg = Filename.concat directory "xdg" in
      let home = Filename.concat directory "home" in
      Unix.mkdir xdg 0o755;
      Unix.mkdir home 0o755;
      let config_dir = Filename.concat xdg "ocaml-agent" in
      Unix.mkdir config_dir 0o755;
      write (Filename.concat config_dir "config.toml") "[agent\n";
      let base =
        environment_without (config_env_names @ ["XDG_CONFIG_HOME"; "HOME"])
      in
      let env entries = Array.append base (Array.of_list entries) in
      let status, _out, err =
        run_env_child
          (env
             [ "OCAML_AGENT_CONFIG=";
               "XDG_CONFIG_HOME=" ^ xdg; "HOME=" ^ home ])
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let status, _out, err =
        run_env_child
          (env
             [ "OCAML_AGENT_CONFIG=   ";
               "XDG_CONFIG_HOME=" ^ xdg; "HOME=" ^ home ])
      in
      assert (status <> Unix.WEXITED 0);
      assert (contains err "configuration path must not be empty"))

let test_load_error_path () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "bad.toml" in
      let secret = "credential-value" in
      write path
        (Printf.sprintf "[search]\nkagi_api_key = [\"%s\"]\n" secret);
      let status, _out, err = run_config_child path in
      assert (status <> Unix.WEXITED 0);
      assert (contains err path);
      assert (contains err "search.kagi_api_key must be a string");
      assert (not (contains err secret)))

let test_default_path_precedence () =
  with_temp_dir (fun directory ->
      let xdg = Filename.concat directory "xdg" in
      let home = Filename.concat directory "home" in
      Unix.putenv "XDG_CONFIG_HOME" xdg;
      Unix.putenv "HOME" home;
      assert
        (Config.default_path ()
        = Some (Filename.concat (Filename.concat xdg "ocaml-agent") "config.toml"));
      Unix.putenv "XDG_CONFIG_HOME" "";
      assert
        (Config.default_path ()
        = Some (Filename.concat (Filename.concat home ".config/ocaml-agent") "config.toml")))

let test_subagent_depth_defaults () =
  let env = environment_without config_env_names in
  let status, out, err = run_test_child ["--depth-default-child"] env in
  assert (status = Unix.WEXITED 0);
  assert (err = "");
  assert (contains out "max_depth=1 depth=0")

let test_example_subagent_defaults () =
  let path = Test_support.project_file "ocaml-agent.example.toml" in
  let document = ok (Config.parse_file path) in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "OCAML_AGENT_SUBAGENT_MAX_DEPTH" mappings = Some "1");
  assert (List.assoc_opt "OCAML_AGENT_SUBAGENT_TIMEOUT" mappings = Some "60")

let test_example_terminal_color () =
  let path = Test_support.project_file "ocaml-agent.example.toml" in
  let document = ok (Config.parse_file path) in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "OCAML_AGENT_COLOR" mappings = Some "auto");
  assert (List.assoc_opt "OCAML_AGENT_SHOW_THINKING" mappings = Some "false")

let test_terminal_presentation_settings_apply () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "terminal.toml" in
      write path
        "[terminal]\ninput_prompt = \"you> \"\nagent_prefix = \"agent> \"\n";
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "OCAML_AGENT_INPUT_PROMPT=you> ");
      assert (contains out "OCAML_AGENT_AGENT_PREFIX=agent> "))

let test_example_prompt_settings_are_commented () =
  let path = Test_support.project_file "ocaml-agent.example.toml" in
  let channel = open_in_bin path in
  let text =
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  assert (contains text "# system_prompt_file =");
  assert (contains text "# append_system_prompt_file =");
  assert (contains text "# context_dir =");
  assert (contains text "# project_dir =");
  assert (contains text "# project_read_only =");
  assert (contains text "# stats_path =");
  assert (contains text "# endpoint =");
  assert (contains text "# endpoint_model =");
  assert (contains text "# endpoint_api_key =")

let test_project_cli_precedence () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let config_project = Filename.concat directory "config-project" in
      let cli_project = Filename.concat directory "cli-project" in
      let cli_read_only = Filename.concat directory "cli-read-only" in
      let env_project = Filename.concat directory "env-project" in
      List.iter (fun path -> Unix.mkdir path 0o755)
        [config_project; cli_project; cli_read_only; env_project];
      let project_link = Filename.concat directory "project-link" in
      Unix.symlink cli_project project_link;
      let config_path = Filename.concat directory "project.toml" in
      write config_path
        (Printf.sprintf
           "[agent]\nsession_dir = %S\nproject_dir = %S\nproject_read_only = true\n"
           sessions config_project);
      let clean_env = environment_without config_env_names in
      let status, _out, err =
        run_command ["--config"; config_path; "new"; "config-attached"] clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "config-attached" config_project true;
      let status, _out, err =
        run_command
          ["--config"; config_path; "new"; "cli-rw"; "--project"; project_link]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "cli-rw" cli_project false;
      let status, _out, err =
        run_command
          ["--config"; config_path; "--project-read-only"; cli_read_only;
           "new"; "cli-ro"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "cli-ro" cli_read_only true;
      let env =
        Array.append clean_env
          (Array.of_list
             [ "OCAML_AGENT_PROJECT_DIR=" ^ env_project;
               "OCAML_AGENT_PROJECT_READ_ONLY=0" ])
      in
      let status, _out, err = run_command ["--config"; config_path; "new"; "env-rw"] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "env-rw" env_project false;
      let status, _out, err =
        run_command
          ["--project"; cli_project; "--project-read-only"; cli_read_only;
           "new"; "exclusive"]
          clean_env
      in
      assert (status = Unix.WEXITED 2);
      assert (contains err "mutually exclusive");
      let status, _out, err =
        run_command
          ["--project"; cli_project; "--project"; cli_project; "new"; "duplicate"]
          clean_env
      in
      assert (status = Unix.WEXITED 2);
      assert (contains err "duplicate project option");
      let status, _out, err =
        run_command
          ["--project-read-only"; cli_read_only; "--project-read-only";
           cli_read_only; "new"; "duplicate-ro"]
          clean_env
      in
      assert (status = Unix.WEXITED 2);
      assert (contains err "duplicate project option");
      let status, _out, err =
        run_command ["--project"; ""; "new"; "empty"] clean_env
      in
      assert (status = Unix.WEXITED 2);
      assert (contains err "project directory must not be empty"))

let test_project_validation_scope () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let skills = Filename.concat directory "skills" in
      let project = Filename.concat directory "project" in
      let missing = Filename.concat directory "missing" in
      Unix.mkdir skills 0o755;
      Unix.mkdir project 0o755;
      let config_path = Filename.concat directory "missing-project.toml" in
      write config_path
        (Printf.sprintf
           "[agent]\nsession_dir = %S\nproject_dir = %S\n[inputs]\nskills = %S\n"
           sessions missing skills);
      let clean_env = environment_without config_env_names in
      let status, _out, err =
        run_command ["--config"; config_path; "skills-list"] clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let status, _out, err =
        run_command ["--config"; config_path; "new"; "invalid-config"] clean_env
      in
      assert (status = Unix.WEXITED 1);
      assert (contains err missing);
      let status, _out, err =
        run_command ["--project"; missing; "skills-list"] clean_env
      in
      assert (status = Unix.WEXITED 1);
      assert (contains err missing);
      let env =
        Array.append clean_env
          (Array.of_list
             [ "OCAML_AGENT_PROJECT_DIR=" ^ project;
               "OCAML_AGENT_PROJECT_READ_ONLY=invalid" ])
      in
      let status, _out, err = run_command ["new"; "invalid-mode"] env in
      assert (status = Unix.WEXITED 1);
      assert (contains err "OCAML_AGENT_PROJECT_READ_ONLY");
      let env_without_project =
        Array.append clean_env
          (Array.of_list ["OCAML_AGENT_PROJECT_READ_ONLY=invalid"])
      in
      let status, _out, err =
        run_command ["new"; "invalid-mode-no-project"] env_without_project
      in
      assert (status = Unix.WEXITED 1);
      assert (contains err "OCAML_AGENT_PROJECT_READ_ONLY");
      let status, _out, err =
        run_command ["--config"; config_path; "skills-list"] env_without_project
      in
      assert (status = Unix.WEXITED 1);
      assert (contains err "OCAML_AGENT_PROJECT_READ_ONLY"))

let test_project_session_directory_overlap () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let descendant = Filename.concat sessions "attached" in
      Unix.mkdir sessions 0o755;
      Unix.mkdir descendant 0o755;
      let clean_env = environment_without config_env_names in
      let expect_overlap project id =
        let status, _out, err =
          run_command
            ["--session-dir"; sessions; "--project"; project; "new"; id]
            clean_env
        in
        assert (status = Unix.WEXITED 1);
        assert (contains err "outside the attached project")
      in
      expect_overlap sessions "equal";
      expect_overlap directory "ancestor";
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "--project"; descendant; "new"; "descendant"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = ""))

let test_default_project_is_cwd () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let previous = Sys.getcwd () in
      Fun.protect
        ~finally:(fun () -> Unix.chdir previous)
        (fun () ->
          Unix.chdir project;
          let status, _out, err =
            run_command [ "new"; "default" ] (environment_without config_env_names)
          in
          assert (status = Unix.WEXITED 0);
          assert (err = "");
          let sessions = Filename.concat project "sessions" in
          assert_header_project sessions "default" (Unix.realpath project) false;
          let read_only_env =
            Array.append (environment_without config_env_names)
              [| "OCAML_AGENT_PROJECT_READ_ONLY=true" |]
          in
          let status, _out, err =
            run_command [ "new"; "default-read-only" ] read_only_env
          in
          assert (status = Unix.WEXITED 0);
          assert (err = "");
          assert_header_project sessions "default-read-only"
            (Unix.realpath project) true))

let test_project_fork_and_import_cli () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let read_write = Filename.concat directory "read-write" in
      let read_only = Filename.concat directory "read-only" in
      Unix.mkdir read_write 0o755;
      Unix.mkdir read_only 0o755;
      let clean_env = environment_without config_env_names in
      let status, _out, err =
        run_command ["--session-dir"; sessions; "new"; "source"] clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "append"; "source"; "user"; "hello"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let source_path = Filename.concat sessions "source.jsonl" in
      let entry_id = session_entry_id source_path in
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "--project"; read_write; "fork"; "source";
           entry_id; "fork-rw"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "fork-rw" (Unix.realpath read_write) false;
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "--project-read-only"; read_only; "fork";
           "source"; entry_id; "fork-ro"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "fork-ro" (Unix.realpath read_only) true;
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "fork"; "source"; entry_id; "fork-isolated"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "fork-isolated" (Unix.realpath (Sys.getcwd ())) false;
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "--project"; read_write; "import-pi";
           source_path; "imported-rw"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "imported-rw" (Unix.realpath read_write) false;
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "--project-read-only"; read_only; "import-pi";
           source_path; "imported-ro"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "imported-ro" (Unix.realpath read_only) true;
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "import-pi"; source_path; "imported-isolated"]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert_header_project sessions "imported-isolated" (Unix.realpath (Sys.getcwd ())) false)

let test_project_rpc_server_inheritance () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      let sessions = Filename.concat directory "sessions" in
      let log = Filename.concat directory "rpc-environment" in
      let fake_bin = Filename.concat directory "fake-rpc-bin" in
      Unix.mkdir project 0o755;
      write fake_bin
        "#!/bin/sh\nprintf '%s\\n' \"$OCAML_AGENT_PROJECT_DIR\" \"$OCAML_AGENT_PROJECT_READ_ONLY\" > \"$PROJECT_ENV_LOG\"\n";
      Unix.chmod fake_bin 0o755;
      let env =
        Array.append (environment_without config_env_names)
          (Array.of_list
             [ "OCAML_AGENT_BIN=" ^ fake_bin; "PROJECT_ENV_LOG=" ^ log ])
      in
      let status, _out, err =
        run_command
          ["--session-dir"; sessions; "--project"; project; "terminal";
           "--id"; "rpc"; "--provider-model"; "provider/model";
           "--models-path"; "models.json"]
          env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert
        (read_text log = Unix.realpath project ^ "\nfalse\n"))

let test_terminal_style_color_decision () =
  let enabled = Terminal_style.color_enabled in
  assert
    (enabled ~mode:Terminal_style.Always ~stdout_isatty:false
       ~term:(Some "dumb") ~no_color:(Some "1"));
  assert
    (not
       (enabled ~mode:Terminal_style.Never ~stdout_isatty:true
          ~term:(Some "xterm") ~no_color:None));
  assert
    (enabled ~mode:Terminal_style.Auto ~stdout_isatty:true
       ~term:(Some "xterm-256color") ~no_color:None);
  assert
    (not
       (enabled ~mode:Terminal_style.Auto ~stdout_isatty:false
          ~term:(Some "xterm-256color") ~no_color:None));
  assert
    (not
       (enabled ~mode:Terminal_style.Auto ~stdout_isatty:true
          ~term:(Some "dumb") ~no_color:None));
  assert
    (not
       (enabled ~mode:Terminal_style.Auto ~stdout_isatty:true
          ~term:(Some "xterm-256color") ~no_color:(Some "1")));
  assert
    (enabled ~mode:Terminal_style.Auto ~stdout_isatty:true
       ~term:(Some "xterm-256color") ~no_color:(Some ""));
  assert
    (enabled ~mode:Terminal_style.Auto ~stdout_isatty:true ~term:None
       ~no_color:None)

let test_cli_help () =
  let env = environment_without config_env_names in
  List.iter
    (fun option ->
      let status, out, err = run_command [ option ] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "usage:");
      assert (contains out "README.md");
      assert (contains out "--provider-model");
      assert (contains out "pre-command");
      assert (contains out "Per-command help is not provided"))
    [ "--help"; "-h" ];
  let status, out, _err = run_command [ "run"; "--help" ] env in
  assert (status <> Unix.WEXITED 0);
  assert (not (contains out "usage:"))

let test_cli_global_options_stop_at_prompt_words () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let clean_env = environment_without config_env_names in
      let status, _out, err =
        run_command [ "--session-dir"; sessions; "new"; "demo" ] clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let literal_sessions = Filename.concat directory "prompt-sessions" in
      let literal_config = Filename.concat directory "prompt-config.toml" in
      let status, _out, err =
        run_command
          [ "--session-dir"; sessions; "append"; "demo"; "user"; "hello";
            "--session-dir"; literal_sessions; "--config"; literal_config ]
          clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let saved = read_text (Filename.concat sessions "demo.jsonl") in
      assert
        (contains saved
           ("hello --session-dir " ^ literal_sessions ^ " --config " ^ literal_config));
      let request_log = Filename.concat directory "rpc-request" in
      let fake_server = Filename.concat directory "fake-rpc-server" in
      write fake_server "#!/bin/sh\ncat > \"$RPC_REQUEST_LOG\"\n";
      Unix.chmod fake_server 0o755;
      let env =
        Array.append clean_env
          (Array.of_list
             [ "OCAML_AGENT_BIN=" ^ fake_server; "RPC_REQUEST_LOG=" ^ request_log ])
      in
      let status, _out, err =
        run_command
          [ "--session-dir"; sessions; "rpc-client"; "--id"; "client";
            "--provider-model"; "provider/model"; "--models-path"; "unused";
            "--session-dir"; literal_sessions; "--config"; literal_config ]
          env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert
        (contains (read_text request_log)
           ("--session-dir " ^ literal_sessions ^ " --config " ^ literal_config)))

let test_cli_duplicate_global_options () =
  with_temp_dir (fun directory ->
      let clean_env = environment_without config_env_names in
      let first = Filename.concat directory "first.toml" in
      let second = Filename.concat directory "second.toml" in
      write first "[agent]\n";
      write second "[agent]\n";
      let status, _out, err =
        run_command [ "--config"; first; "--config"; second; "list" ] clean_env
      in
      assert (status = Unix.WEXITED 2);
      assert (contains err "duplicate --config option");
      let first_dir = Filename.concat directory "first-sessions" in
      let second_dir = Filename.concat directory "second-sessions" in
      let status, _out, err =
        run_command
          [ "new"; "demo"; "--session-dir"; first_dir; "--session-dir"; second_dir ]
          clean_env
      in
      assert (status = Unix.WEXITED 2);
      assert (contains err "duplicate --session-dir option"))

let test_cli_value_alias_errors () =
  let clean_env = environment_without config_env_names in
  let color_env =
    Array.append clean_env (Array.of_list [ "OCAML_AGENT_COLOR=sometimes" ])
  in
  let status, _out, err = run_command [ "terminal" ] color_env in
  assert (status = Unix.WEXITED 1);
  assert (contains err "true/on/yes");
  assert (contains err "false/off/no");
  let thinking_env =
    Array.append clean_env (Array.of_list [ "OCAML_AGENT_SHOW_THINKING=perhaps" ])
  in
  let status, _out, err = run_command [ "terminal" ] thinking_env in
  assert (status = Unix.WEXITED 1);
  assert (contains err "true/1/on/yes");
  assert (contains err "false/0/off/no")

let test_cli_pager_shell_words () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let clean_env = environment_without config_env_names in
      let status, _out, err =
        run_command [ "--session-dir"; sessions; "new"; "page-demo" ] clean_env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let pager = Filename.concat directory "pager with space" in
      write pager "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$PAGER_LOG\"\n";
      Unix.chmod pager 0o755;
      let log = Filename.concat directory "pager-args" in
      let pager_value = "\"" ^ pager ^ "\" --flag \"two words\"" in
      let env =
        Array.append clean_env
          (Array.of_list [ "PAGER=" ^ pager_value; "PAGER_LOG=" ^ log ])
      in
      let status, _out, err =
        run_command [ "--session-dir"; sessions; "page"; "page-demo" ] env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let args = read_text log in
      assert (contains args "--flag\n");
      assert (contains args "two words\n"))

let test_cli_list_filters_invalid_ids () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      Unix.mkdir sessions 0o755;
      List.iter (fun name -> write (Filename.concat sessions name) "")
        [ "good.jsonl"; "good_2.jsonl"; "bad name.jsonl"; "bad+name.jsonl";
          ".jsonl" ];
      let status, out, err =
        run_command [ "--session-dir"; sessions; "list" ]
          (environment_without config_env_names)
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let names =
        String.split_on_char '\n' out |> List.filter (fun name -> name <> "")
        |> List.sort String.compare
      in
      assert (names = [ "good"; "good_2" ]))

let () =
  if Array.length Sys.argv = 3 && Sys.argv.(1) = "--config-child" then
    config_child Sys.argv.(2)
  else if Array.length Sys.argv = 2 && Sys.argv.(1) = "--env-child" then
    env_child ()
  else if Array.length Sys.argv = 2 && Sys.argv.(1) = "--depth-default-child" then (
    match Subagent_depth.max_depth (), Subagent_depth.current_depth () with
    | Ok max_depth, Ok depth ->
      Printf.printf "max_depth=%d depth=%d\n" max_depth depth;
      exit 0
    | Error error, _ | _, Error error ->
      prerr_endline error;
      exit 1)
  else begin
    test_parse_valid ();
    test_parse_errors ();
    test_mappings ();
    test_auto_compact_mappings ();
    test_profile_validation ();
    test_profile_name_config_boundaries ();
    Test_support.run_isolated test_profile_apply;
    Test_support.run_isolated test_apply_and_cli;
    test_empty_mapped_values ();
    Test_support.run_isolated test_prompt_settings_apply;
    Test_support.run_isolated test_prompt_env_overrides_toml;
    Test_support.run_isolated test_terminal_presentation_settings_apply;
    test_config_path_selection ();
    test_load_error_path ();
    test_example_terminal_color ();
    test_example_subagent_defaults ();
    test_subagent_depth_defaults ();
    test_example_prompt_settings_are_commented ();
    test_project_cli_precedence ();
    test_project_validation_scope ();
    test_project_session_directory_overlap ();
    test_default_project_is_cwd ();
    test_project_fork_and_import_cli ();
    test_project_rpc_server_inheritance ();
    test_terminal_style_color_decision ();
    test_cli_help ();
    test_cli_global_options_stop_at_prompt_words ();
    test_cli_duplicate_global_options ();
    test_cli_value_alias_errors ();
    test_cli_pager_shell_words ();
    test_cli_list_filters_invalid_ids ();
    Test_support.run_isolated test_default_path_precedence;
    print_endline "test_config: ok"
  end
