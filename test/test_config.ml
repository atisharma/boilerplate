module Config = Boilerplate.Config
module Model_profile = Boilerplate.Model_profile
module Validation = Boilerplate.Validation
module Subagent_role = Boilerplate.Subagent_role
module Terminal_style = Boilerplate.Terminal_style
module Subagent_depth = Boilerplate.Subagent_depth
module Version = Boilerplate.Version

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
  [ "BOILERPLATE_CONFIG"; "BOILERPLATE_SESSION_DIR";
    "BOILERPLATE_PROJECT_DIR"; "BOILERPLATE_PROJECT_READ_ONLY";
    "BOILERPLATE_MAX_TURNS";
    "BOILERPLATE_OUTPUT_LIMIT_RETRIES";
    "BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES";
    "BOILERPLATE_AUTO_COMPACT"; "BOILERPLATE_AUTO_COMPACT_PERCENT";
    "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS"; "BOILERPLATE_AUTO_COMPACT_MAX_TOKENS";
    "BOILERPLATE_SYSTEM_PROMPT_FILE"; "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE";
    "BOILERPLATE_CONTEXT_DIR"; "BOILERPLATE_DOCS_DIR";
    "BOILERPLATE_MODELS"; "BOILERPLATE_MODEL"; "BOILERPLATE_PROFILE";
    "BOILERPLATE_PROFILES";
    "BOILERPLATE_VALIDATION";
    "BOILERPLATE_SUBAGENTS";
    "BOILERPLATE_MODEL_CONNECT_TIMEOUT"; "BOILERPLATE_MODEL_TIMEOUT";
    "BOILERPLATE_SANDBOX"; "BOILERPLATE_SANDBOX_ENV_FILE";
    "BOILERPLATE_TOOL_TIMEOUT"; "BOILERPLATE_SANDBOX_NETWORK";
    "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS";
    "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS";
    "BOILERPLATE_SANDBOX_SECRETS_MOUNTS";
    "BOILERPLATE_SANDBOX_PATH_PREPEND";
    "BOILERPLATE_SEARCH_URL"; "BOILERPLATE_SEARCH_CACHE"; "SEARCH_STATS_PATH";
    "BOILERPLATE_SEARCH_COMMAND"; "BOILERPLATE_SEARCH_COMMAND_TIMEOUT";
    "KAGI_API_KEY"; "MOJEEK_API_KEY";
    "BOILERPLATE_RERANK_URL"; "BOILERPLATE_RERANK_MODEL";
    "BOILERPLATE_RERANK_API_KEY"; "BOILERPLATE_RERANK_FORMAT";
    "BOILERPLATE_RERANK_TIMEOUT"; "CURL";
    "PAGER"; "BOILERPLATE_SKILLS"; "BOILERPLATE_MEMORY";
    "BOILERPLATE_SUBAGENT_TIMEOUT"; "BOILERPLATE_SUBAGENT_MAX_DEPTH";
    "BOILERPLATE_SUBAGENT_DEPTH"; "BOILERPLATE_SUBAGENT_LINEAGE";
    "BOILERPLATE_BIN"; "BOILERPLATE_COLOR";
    "BOILERPLATE_INPUT_PROMPT"; "BOILERPLATE_AGENT_PREFIX";
    "BOILERPLATE_SHOW_THINKING" ]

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
  let path = Filename.temp_file "boilerplate-config-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name value;
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value when value <> "" -> Unix.putenv name value
      | _ -> Unix.putenv name "")
    f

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
  | Error error ->
    if not (contains error fragment) then
      failwith (Printf.sprintf "expected %S in error %S" fragment error)
  | Ok _ -> failwith ("expected parse error: " ^ fragment)

let test_parse_errors () =
  expect_parse_error "line 3: duplicate key" "[agent]\nsession_dir = 'a'\nsession_dir = 'b'\n";
  expect_parse_error "Syntax error on line" "[agent]\nnot-an-assignment\n";
  expect_parse_error "Syntax error on line" "[agent]\nmax_turns = nope\n";
  expect_parse_error "Syntax error on line" "[agent]\nsession_dir = 'oops\n";
  expect_parse_error "Syntax error on line" "[search]\nnames = ['a' 'b']\n";
  expect_parse_error "Syntax error on line" "[agent]\nmax_turns = 1 extra\n";
  expect_parse_error "Syntax error on line" "[agent\n";
  expect_parse_error "line 2: table [agent] is defined more than once"
    "[agent]\n[agent]\n"

let test_parse_toml_1_0_strings () =
  let document =
    ok
      (Config.parse
         {|[agent]
"session_dir" = """
first
second"""
literal = '''
third
fourth'''
escaped = "quote:\" backslash:\\ tab:\t unicode:\u0041"
|})
  in
  assert
    (List.assoc_opt "agent.session_dir" document
    = Some (Config.String "first\nsecond"));
  assert
    (List.assoc_opt "agent.literal" document
    = Some (Config.String "third\nfourth"));
  assert
    (List.assoc_opt "agent.escaped" document
    = Some (Config.String "quote:\" backslash:\\ tab:\t unicode:A"))

let test_parse_toml_1_0_keys_and_arrays () =
  let document =
    ok
      (Config.parse
         "agent.session_dir = \"./dotted\"\n\"agent\".\"max_turns\" = 1_000\n")
  in
  assert
    (List.assoc_opt "agent.session_dir" document
    = Some (Config.String "./dotted"));
  assert (List.assoc_opt "agent.max_turns" document = Some (Config.Integer 1000));
  let document =
    ok
      (Config.parse
         {|[search]
names = [
  "a", # inline comment
  'b',
]
|})
  in
  assert
    (List.assoc_opt "search.names" document
    = Some (Config.Array [ Config.String "a"; Config.String "b" ]))

let test_parse_rejects_unsupported_values () =
  let expect_error fragment text =
    match Config.parse text with
    | Error error -> assert (contains error fragment)
    | Ok _ -> failwith ("expected parse error: " ^ fragment)
  in
  expect_error "line 2: agent.max_turns: floats are not supported"
    "[agent]\nmax_turns=1.5\n";
  expect_error "date" "[agent]\nsession_dir=1979-05-27\n";
  expect_error "datetime" "[agent]\nsession_dir=1979-05-27T07:32:00Z\n";
  expect_error "inline table" "[agent]\nsession_dir={path=\"x\"}\n";
  expect_error "nested array" "[search]\nnames=[[\"a\"]]\n";
  expect_error "arrays of tables" "[[agent]]\nmax_turns=1\n";
  expect_error "profile table must be" "[profiles.x.y]\nprovider='p'\n";
  expect_error "line 1: profiles table requires a name"
    "[profiles]\n[profiles.routine]\nprovider='p'\nmodel='m'\nthinking='off'\n";
  expect_error "validation table must be" "[validation.x.y]\nstdin=true\n";
  expect_error "validation table requires a name"
    "[validation]\n[validation.lint]\nextensions=[\".txt\"]\ncommand=[\"/bin/true\"]\n";
  expect_error "subagent role table must be" "[subagents.x.y]\nprofile='p'\n";
  expect_error "subagents table requires a name"
    "[subagents]\n[subagents.reviewer]\nprofile='routine'\n";
  let document = ok (Config.parse "[agent]\nunknown=1\n") in
  match Config.mappings document with
  | Error error -> assert (contains error "unknown configuration key agent.unknown")
  | Ok _ -> failwith "unknown configuration key was accepted"

let test_parse_toml_1_0_named_tables_and_diagnostics () =
  let document =
    ok
      (Config.parse
         "profiles.routine.provider = \"p\"\nprofiles.routine.model = \"m\"\nprofiles.routine.thinking = \"off\"\n")
  in
  (match Config.mappings document with
   | Ok _ -> ()
   | Error error -> failwith ("dotted named table was rejected: " ^ error));
  expect_parse_error "duplicate configuration key"
    "\"agent.max_turns\" = 1\n[agent]\nmax_turns = 2\n";
  let secret = "SUPER_SECRET_TOKEN_123" in
  match Config.parse ("[agent]\nsession_dir = \"" ^ secret ^ "\n") with
  | Error error -> assert (not (contains error secret))
  | Ok _ -> failwith "unterminated secret string was accepted"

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
output_limit_retries = 3
max_identical_tool_failures = 2
system_prompt_file = "./prompts/system.md"
append_system_prompt_file = "./prompts/append.md"
context_dir = "./prompts/context"
docs_dir = "./docs"
[models]
registry = "./models.json"
default = "provider/model"
profile = "routine"
connect_timeout_seconds = 2
timeout_seconds = 20
[sandbox]
wrapper = "./sandbox.sh"
env_file = "./sandbox.env"
tool_timeout_seconds = 10
network = "LAN"
read_only_mounts = ["/tmp/ro"]
read_write_mounts = ["/tmp/rw"]
secrets_mounts = ["/tmp/secrets"]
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
binary = "./boilerplate"
[terminal]
color = "always"
input_prompt = "you> "
agent_prefix = "agent> "
show_thinking = true
[profiles.routine]
provider = "local"
model = "model-name"
thinking = "medium"
|})
  in
  let mappings = ok (Config.mappings document) in
  let check name expected =
    assert (List.assoc_opt name mappings = Some expected)
  in
  check "BOILERPLATE_SESSION_DIR" "./sessions";
  check "BOILERPLATE_PROJECT_DIR" "/tmp/project";
  check "BOILERPLATE_PROJECT_READ_ONLY" "true";
  check "BOILERPLATE_MAX_TURNS" "5";
  check "BOILERPLATE_OUTPUT_LIMIT_RETRIES" "3";
  check "BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES" "2";
  check "BOILERPLATE_SYSTEM_PROMPT_FILE" "./prompts/system.md";
  check "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE" "./prompts/append.md";
  check "BOILERPLATE_INPUT_PROMPT" "you> ";
  check "BOILERPLATE_AGENT_PREFIX" "agent> ";
  check "BOILERPLATE_SHOW_THINKING" "true";
  check "BOILERPLATE_CONTEXT_DIR" "./prompts/context";
  check "BOILERPLATE_DOCS_DIR" "./docs";
  check "BOILERPLATE_MODELS" "./models.json";
  check "BOILERPLATE_MODEL" "provider/model";
  check "BOILERPLATE_PROFILE" "routine";
  let profiles_json = List.assoc "BOILERPLATE_PROFILES" mappings in
  let profiles =
    ok (Model_profile.parse_json (Yojson.Basic.from_string profiles_json))
  in
  assert (List.length profiles = 1);
  let profile = List.hd profiles in
  assert (profile.Model_profile.name = "routine");
  assert (profile.Model_profile.provider = "local");
  assert (profile.Model_profile.model = "model-name");
  assert (profile.Model_profile.thinking = "medium");
  check "BOILERPLATE_MODEL_CONNECT_TIMEOUT" "2";
  check "BOILERPLATE_MODEL_TIMEOUT" "20";
  check "BOILERPLATE_SANDBOX" "./sandbox.sh";
  check "BOILERPLATE_SANDBOX_ENV_FILE" "./sandbox.env";
  check "BOILERPLATE_TOOL_TIMEOUT" "10";
  check "BOILERPLATE_SANDBOX_NETWORK" "lan";
  check "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS" "[\"/tmp/ro\"]";
  check "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" "[\"/tmp/rw\"]";
  check "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" "[\"/tmp/secrets\"]";
  check "BOILERPLATE_SANDBOX_PATH_PREPEND" "[\"/tmp/ro\"]";
  check "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search";
  check "BOILERPLATE_SEARCH_CACHE" "./cache";
  check "SEARCH_STATS_PATH" "./stats.jsonl";
  check "BOILERPLATE_SEARCH_COMMAND"
    "[\"generic-search\",\"--json\",\"{limit}\",\"{query}\"]";
  check "BOILERPLATE_SEARCH_COMMAND_TIMEOUT" "4";
  check "KAGI_API_KEY" "kagi";
  check "MOJEEK_API_KEY" "mojeek";
  check "BOILERPLATE_RERANK_URL" "http://127.0.0.1:9/rerank";
  check "BOILERPLATE_RERANK_MODEL" "local-reranker";
  check "BOILERPLATE_RERANK_API_KEY" "rerank-secret";
  check "BOILERPLATE_RERANK_FORMAT" "deepinfra";
  check "BOILERPLATE_RERANK_TIMEOUT" "6";
  check "CURL" "./curl";
  check "PAGER" "./pager";
  check "BOILERPLATE_SKILLS" "./skills";
  check "BOILERPLATE_MEMORY" "./memory";
  check "BOILERPLATE_SUBAGENT_TIMEOUT" "8";
  check "BOILERPLATE_SUBAGENT_MAX_DEPTH" "2";
  check "BOILERPLATE_BIN" "./boilerplate";
  check "BOILERPLATE_COLOR" "always";
  assert
    (match Config.mappings [ ("unknown.key", Config.String "x") ] with
    | Error error -> contains error "unknown configuration key unknown.key"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("agent.project_read_only", Config.Boolean false) ] with
    | Ok mappings -> List.assoc_opt "BOILERPLATE_PROJECT_READ_ONLY" mappings = Some "false"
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
    (match Config.mappings [ ("agent.output_limit_retries", Config.Integer (-1)) ] with
    | Error error -> contains error "must be a non-negative integer"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("agent.max_identical_tool_failures", Config.Boolean true) ] with
    | Error error -> contains error "must be an integer"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("agent.output_limit_retries", Config.Integer 0) ] with
    | Ok mappings -> List.assoc_opt "BOILERPLATE_OUTPUT_LIMIT_RETRIES" mappings = Some "0"
    | Error _ -> false);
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
    | Ok mappings -> List.assoc_opt "BOILERPLATE_COLOR" mappings = Some "never"
    | Error _ -> false);
  assert
    (match Config.mappings [ ("rerank.format", Config.String "invalid") ] with
    | Error error -> contains error "rerank.format must be"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("sandbox.network", Config.String "invalid") ] with
    | Error error -> contains error "invalid network policy"
    | Ok _ -> false);
  assert
    (match Config.mappings [ ("sandbox.env_file", Config.Integer 1) ] with
    | Error error -> contains error "sandbox.env_file must be a string"
    | Ok _ -> false);
  assert
    (match
       Config.mappings
         [ ("sandbox.secrets_mounts", Config.Array [ Config.Integer 1 ]) ]
     with
    | Error error -> contains error "sandbox.secrets_mounts must be an array of strings"
    | Ok _ -> false);
  assert
    (match
       Config.mappings
         [ ("sandbox.read_write_mounts",
            Config.Array [ Config.String "/tmp/extra" ]) ]
     with
     | Ok mappings ->
       List.assoc_opt "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS" mappings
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

let test_tilde_path_mappings () =
  with_temp_dir (fun directory ->
      let home = Filename.concat directory "home" in
      Unix.mkdir home 0o755;
      with_env "HOME" home (fun () ->
          let document =
            ok
              (Config.parse
                 {|
[agent]
session_dir = "~/sessions"
project_dir = "~/project"
system_prompt_file = "~/prompts/system.md"
append_system_prompt_file = "~/prompts/append.md"
context_dir = "~/context"
docs_dir = "~/docs"
[models]
registry = "~/models.json"
[sandbox]
wrapper = "~/bin/sandbox"
env_file = "~/sandbox.env"
read_only_mounts = ["~/ro", "/abs"]
read_write_mounts = ["~/rw"]
secrets_mounts = ["~/secrets"]
path_prepend = ["~/bin"]
[search]
cache_dir = "~/cache"
stats_path = "~/stats.jsonl"
command = ["~/bin/search", "--config", "~/keep"]
[inputs]
skills = "~/skills"
memory = "~/memory"
[rpc]
binary = "~/bin/boilerplate"
|})
          in
          let mappings = ok (Config.mappings document) in
          let check name expected =
            assert (List.assoc_opt name mappings = Some expected)
          in
          check "BOILERPLATE_SESSION_DIR" (home ^ "/sessions");
          check "BOILERPLATE_PROJECT_DIR" (home ^ "/project");
          check "BOILERPLATE_SYSTEM_PROMPT_FILE"
            (home ^ "/prompts/system.md");
          check "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE"
            (home ^ "/prompts/append.md");
          check "BOILERPLATE_CONTEXT_DIR" (home ^ "/context");
          check "BOILERPLATE_DOCS_DIR" (home ^ "/docs");
          check "BOILERPLATE_MODELS" (home ^ "/models.json");
          check "BOILERPLATE_SANDBOX" (home ^ "/bin/sandbox");
          check "BOILERPLATE_SANDBOX_ENV_FILE" (home ^ "/sandbox.env");
          check "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS"
            (Printf.sprintf "[\"%s/ro\",\"/abs\"]" home);
          check "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS"
            (Printf.sprintf "[\"%s/rw\"]" home);
          check "BOILERPLATE_SANDBOX_SECRETS_MOUNTS"
            (Printf.sprintf "[\"%s/secrets\"]" home);
          check "BOILERPLATE_SANDBOX_PATH_PREPEND"
            (Printf.sprintf "[\"%s/bin\"]" home);
          check "BOILERPLATE_SEARCH_CACHE" (home ^ "/cache");
          check "SEARCH_STATS_PATH" (home ^ "/stats.jsonl");
          check "BOILERPLATE_SEARCH_COMMAND"
            (Printf.sprintf "[\"%s/bin/search\",\"--config\",\"~/keep\"]" home);
          check "BOILERPLATE_SKILLS" (home ^ "/skills");
          check "BOILERPLATE_MEMORY" (home ^ "/memory");
          check "BOILERPLATE_BIN" (home ^ "/bin/boilerplate");
          let relative =
            ok
              (Config.mappings
                 [ ("agent.system_prompt_file",
                    Config.String "./prompts/system.md") ])
          in
          assert
            (List.assoc_opt "BOILERPLATE_SYSTEM_PROMPT_FILE" relative
            = Some "./prompts/system.md");
          with_env "HOME" "" (fun () ->
              match
                Config.mappings
                  [ ("agent.system_prompt_file",
                     Config.String "~/prompts/system.md") ]
              with
              | Error error -> assert (contains error "~ requires HOME")
              | Ok _ -> failwith "tilde path was accepted without HOME");
          let config_path = Filename.concat directory "override.toml" in
          write config_path "[agent]\nmax_turns = 3\n";
          with_env "HOME" home (fun () ->
              let previous =
                Sys.getenv_opt "BOILERPLATE_SYSTEM_PROMPT_FILE"
              in
              Fun.protect
                ~finally:(fun () ->
                  match previous with
                  | Some value when value <> "" ->
                    Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" value
                  | _ -> Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE" "")
                (fun () ->
                  Unix.putenv "BOILERPLATE_SYSTEM_PROMPT_FILE"
                    "~/override.md";
                  ignore (ok (Config.apply ~path:config_path ()));
                  assert
                    (Sys.getenv_opt "BOILERPLATE_SYSTEM_PROMPT_FILE"
                    = Some (home ^ "/override.md"))))))

let test_auto_compact_mappings () =
  let document =
    ok
      (Config.parse
         "[agent]\nauto_compact = false\nauto_compact_percent = 72\nauto_compact_keep_user_turns = 0\nauto_compact_max_tokens = 12345\n")
  in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "BOILERPLATE_AUTO_COMPACT" mappings = Some "false");
  assert (List.assoc_opt "BOILERPLATE_AUTO_COMPACT_PERCENT" mappings = Some "72");
  assert
    (List.assoc_opt "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS" mappings = Some "0");
  assert
    (List.assoc_opt "BOILERPLATE_AUTO_COMPACT_MAX_TOKENS" mappings = Some "12345");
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
    "must be an integer";
  expect_error "agent.auto_compact_max_tokens" (Config.Integer (-1))
    "non-negative integer";
  expect_error "agent.auto_compact_max_tokens" (Config.Boolean true)
    "must be an integer"

let test_session_index_mappings () =
  let document =
    ok
      (Config.parse
         {|[search.session_index]
candidate_limit = 50
recency_weight_percent = 10
half_life_days = 30
busy_timeout_seconds = 5
|})
  in
  let mappings = ok (Config.mappings document) in
  let check name expected =
    assert (List.assoc_opt name mappings = Some expected)
  in
  check "BOILERPLATE_SESSION_INDEX_CANDIDATES" "50";
  check "BOILERPLATE_SESSION_INDEX_RECENCY_WEIGHT_PERCENT" "10";
  check "BOILERPLATE_SESSION_INDEX_HALF_LIFE_DAYS" "30";
  check "BOILERPLATE_SESSION_INDEX_BUSY_TIMEOUT" "5"

let test_session_index_rejects_excessive_recency_weight () =
  let expect_error text fragment =
    let document = ok (Config.parse text) in
    match Config.mappings document with
    | Error error -> assert (contains error fragment)
    | Ok _ -> failwith ("excessive session-index value was accepted: " ^ text)
  in
  expect_error
    "[search.session_index]\nrecency_weight_percent = 101\n"
    "must be at most 100";
  expect_error
    "[search.session_index]\ncandidate_limit = 1001\n"
    "must be at most 1000";
  expect_error
    "[search.session_index]\nhalf_life_days = 36501\n"
    "must be at most 36500";
  expect_error
    "[search.session_index]\nbusy_timeout_seconds = 3601\n"
    "must be at most 3600"

let test_default_profile_selection () =
  let mappings_of text =
    let document = ok (Config.parse text) in
    ok (Config.mappings document)
  in
  let profile value =
    Printf.sprintf
      "[profiles.default]\nprovider='p'\nmodel='m'\nthinking='%s'\n"
      value
  in
  let mappings = mappings_of (profile "high") in
  assert (List.assoc_opt "BOILERPLATE_PROFILE" mappings = Some "default");
  let mappings =
    mappings_of
      ("[models]\nprofile='routine'\n"
       ^ profile "high"
       ^ "[profiles.routine]\nprovider='p'\nmodel='m'\nthinking='low'\n")
  in
  assert (List.assoc_opt "BOILERPLATE_PROFILE" mappings = Some "routine");
  let document =
    ok
      (Config.parse
         "[profiles.default]\nprovider='p'\nmodel='m'\nthinking='high'\n[profiles.routine]\nprovider='p'\nmodel='m'\nthinking='low'\n")
  in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "BOILERPLATE_PROFILE" mappings = Some "default");
  let profiles_json = List.assoc "BOILERPLATE_PROFILES" mappings in
  let profiles = ok (Model_profile.parse_json (Yojson.Basic.from_string profiles_json)) in
  assert (List.length profiles = 2);
  let mappings =
    mappings_of
      "[profiles.routine]\nprovider='p'\nmodel='m'\nthinking='low'\n"
  in
  assert (List.assoc_opt "BOILERPLATE_PROFILE" mappings = None)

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
   | Error error -> assert (contains error "line 1: empty profile table")
   | Ok _ -> failwith "empty profile table was accepted");
  (match Config.parse "[profiles]\nprovider='p'\n" with
   | Error error -> assert (contains error "line 1: profiles table requires a name")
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
  expect_error "Syntax error on line" "has space";
  expect_error "invalid profile name" (String.make 65 'a');
  let name = String.make 64 'a' in
  let document = ok (Config.parse (profile_document name)) in
  let mappings = ok (Config.mappings document) in
  let profiles_json = List.assoc "BOILERPLATE_PROFILES" mappings in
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
      assert (contains out "BOILERPLATE_PROFILE=routine");
      assert (contains out "BOILERPLATE_PROFILES=");
      assert (contains out "\"routine\"");
      let default_path = Filename.concat directory "default-profile.toml" in
      write default_path
        "[profiles.default]\nprovider='p'\nmodel='m'\nthinking='high'\n";
      let status, out, err = run_config_child default_path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_PROFILE=default");
      assert (contains out "\"default\"");
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_PROFILE=routine" |]
      in
      let status, out, err =
        run_test_child [ "--config-child"; default_path ] env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_PROFILE=routine");
      assert (not (contains out "BOILERPLATE_PROFILE=default")))

let validation_apply_config directory =
  let path = Filename.concat directory "validation.toml" in
  write path
    "[agent]\nmax_turns=7\n[validation.toml-rule]\nextensions=[\".txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\n";
  path

let validation_env_json name =
  `Assoc
    [ name,
      `Assoc
        [ "extensions", `List [ `String ".txt" ];
          "command", `List [ `String "/bin/true"; `String "{file}" ] ] ]
  |> Yojson.Basic.to_string

let test_validation_apply_toml_and_absent () =
  with_temp_dir (fun directory ->
      let path = validation_apply_config directory in
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_VALIDATION=");
      assert (contains out "toml-rule");
      assert (contains out "\"stdin\":false");
      let empty_path = Filename.concat directory "empty.toml" in
      write empty_path "[agent]\nmax_turns=3\n";
      let status, out, err = run_config_child empty_path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_VALIDATION=<unset>"))

let test_validation_apply_env_precedence () =
  with_temp_dir (fun directory ->
      let path = validation_apply_config directory in
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_VALIDATION=" ^ validation_env_json "env-rule" |]
      in
      let status, out, err = run_test_child [ "--config-child"; path ] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "env-rule");
      assert (not (contains out "toml-rule")))

let test_validation_apply_env_tilde () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          List.iter (fun name -> Unix.putenv name "") config_env_names;
          let home = Filename.concat directory "home" in
          Unix.mkdir home 0o755;
          Unix.putenv "HOME" home;
          let json =
            `Assoc
              [ "env-rule",
                `Assoc
                  [ "extensions", `List [ `String ".txt" ];
                    "command", `List [ `String "~/bin/check"; `String "{file}" ] ] ]
            |> Yojson.Basic.to_string
          in
          Unix.putenv "BOILERPLATE_VALIDATION" json;
          let path = Filename.concat directory "empty.toml" in
          write path "[agent]\nmax_turns=3\n";
          ignore (ok (Config.apply ~path ()));
          let rules = ok (Validation.env ()) in
          assert
            ((List.hd rules).Validation.command
            = [ home ^ "/bin/check"; "{file}" ])))

let test_validation_apply_empty () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "empty.toml" in
      write path "[agent]\nmax_turns=3\n";
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_VALIDATION=" |]
      in
      let status, out, err = run_test_child [ "--config-child"; path ] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_VALIDATION=\n");
      assert (not (contains out "BOILERPLATE_VALIDATION=<unset>")))

let test_validation_apply_rejects_malformed_env () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          List.iter (fun name -> Unix.putenv name "") config_env_names;
          let path = Filename.concat directory "agent.toml" in
          write path "[agent]\nmax_turns=7\n";
          Unix.putenv "BOILERPLATE_VALIDATION" "not json";
          (match Config.apply ~path () with
           | Error error -> assert (contains error "malformed JSON")
           | Ok _ -> failwith "malformed environment override was accepted");
          assert (Sys.getenv_opt "BOILERPLATE_CONFIG" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_MAX_TURNS" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_VALIDATION" = Some "not json")))

let test_validation_apply_rejects_malformed_toml () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          List.iter (fun name -> Unix.putenv name "") config_env_names;
          let path = Filename.concat directory "invalid.toml" in
          write path
            "[agent]\nmax_turns=7\n[validation.bad]\nextensions=[\".txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\nunknown=true\n";
          (match Config.apply ~path () with
           | Error error -> assert (contains error "unknown configuration key")
           | Ok _ -> failwith "malformed TOML validation was accepted");
          assert (Sys.getenv_opt "BOILERPLATE_CONFIG" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_MAX_TURNS" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_VALIDATION" = Some "")))

let subagent_apply_config directory =
  let path = Filename.concat directory "subagents.toml" in
  write path
    "[agent]\nmax_turns=7\n[subagents.toml-role]\nprofile=\"routine\"\nthinking=\"high\"\ntools=[\"read_file\"]\n";
  path

let subagent_env_json name =
  `Assoc [name, `Assoc ["thinking", `String "low"]]
  |> Yojson.Basic.to_string

let test_subagent_apply_toml_and_absent () =
  with_temp_dir (fun directory ->
      let path = subagent_apply_config directory in
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SUBAGENTS=");
      assert (contains out "toml-role");
      assert (contains out "\"profile\":\"routine\"");
      let empty_path = Filename.concat directory "empty.toml" in
      write empty_path "[agent]\nmax_turns=3\n";
      let status, out, err = run_config_child empty_path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SUBAGENTS=<unset>"));
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "empty.toml" in
      write path "[agent]\nmax_turns=3\n";
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_SUBAGENTS=" |]
      in
      let status, out, err = run_test_child [ "--config-child"; path ] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SUBAGENTS=\n");
      assert (not (contains out "BOILERPLATE_SUBAGENTS=<unset>")))

let test_subagent_apply_env_precedence () =
  with_temp_dir (fun directory ->
      let path = subagent_apply_config directory in
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_SUBAGENTS=" ^ subagent_env_json "env-role" |]
      in
      let status, out, err = run_test_child [ "--config-child"; path ] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "env-role");
      assert (not (contains out "toml-role")))

let test_subagent_apply_empty_env_uses_toml () =
  with_temp_dir (fun directory ->
      let path = subagent_apply_config directory in
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_SUBAGENTS=" |]
      in
      let status, out, err = run_test_child [ "--config-child"; path ] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "toml-role");
      assert (contains out "\"profile\":\"routine\""))

let test_subagent_apply_rejects_invalid_toml_with_valid_env () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          List.iter (fun name -> Unix.putenv name "") config_env_names;
          let valid_env = subagent_env_json "env-role" in
          Unix.putenv "BOILERPLATE_SUBAGENTS" valid_env;
          let path = Filename.concat directory "invalid.toml" in
          write path
            "[agent]\nmax_turns=7\n[subagents.bad]\nprofile=\"Invalid_Value\"\n";
          (match Config.apply ~path () with
           | Error error -> assert (contains error "invalid profile")
           | Ok _ -> failwith "invalid subagent TOML was accepted with valid env");
          assert (Sys.getenv_opt "BOILERPLATE_CONFIG" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_MAX_TURNS" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_SUBAGENTS" = Some valid_env)))

let test_subagent_apply_rejects_malformed_env () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          List.iter (fun name -> Unix.putenv name "") config_env_names;
          let path = Filename.concat directory "agent.toml" in
          write path
            "[agent]\nmax_turns=7\n[subagents.toml-role]\nthinking=\"low\"\n";
          Unix.putenv "BOILERPLATE_SUBAGENTS" "not json";
          (match Config.apply ~path () with
           | Error error -> assert (contains error "malformed JSON")
           | Ok _ -> failwith "malformed subagent environment was accepted");
          assert (Sys.getenv_opt "BOILERPLATE_CONFIG" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_MAX_TURNS" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_SUBAGENTS" = Some "not json")))

let test_subagent_apply_rejects_malformed_toml () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          List.iter (fun name -> Unix.putenv name "") config_env_names;
          let path = Filename.concat directory "invalid.toml" in
          write path
            "[agent]\nmax_turns=7\n[subagents.bad]\nprofile=\"Invalid_Value\"\n";
          (match Config.apply ~path () with
           | Error error -> assert (contains error "invalid profile")
           | Ok _ -> failwith "malformed subagent TOML was accepted");
          assert (Sys.getenv_opt "BOILERPLATE_CONFIG" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_MAX_TURNS" = Some "");
          assert (Sys.getenv_opt "BOILERPLATE_SUBAGENTS" = Some "")))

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
          Unix.putenv "BOILERPLATE_MAX_TURNS" "99";
          Unix.putenv "BOILERPLATE_SEARCH_COMMAND" "[\"env\",\"{query}\"]";
          ignore (ok (Config.apply ~path:config_path ()));
          assert (Sys.getenv_opt "BOILERPLATE_CONFIG" = Some config_path);
          assert (Sys.getenv_opt "BOILERPLATE_SESSION_DIR" = Some sessions);
          assert (Sys.getenv_opt "BOILERPLATE_MAX_TURNS" = Some "99");
          assert
            (Sys.getenv_opt "BOILERPLATE_SEARCH_COMMAND"
            = Some "[\"env\",\"{query}\"]");
          assert
            (Sys.getenv_opt "BOILERPLATE_SEARCH_COMMAND_TIMEOUT" = Some "9");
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
      write path "[sandbox]\nwrapper = \"\"\nenv_file = \"\"\n[rpc]\nbinary = \"\"\n";
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SANDBOX=<unset>");
      assert (contains out "BOILERPLATE_SANDBOX_ENV_FILE=<unset>");
      assert (contains out "BOILERPLATE_BIN=<unset>"))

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
           ("BOILERPLATE_SYSTEM_PROMPT_FILE="
           ^ Filename.concat directory "system.md"));
      assert
        (contains out
           ("BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE="
           ^ Filename.concat directory "append.md"));
      assert
        (contains out
           ("BOILERPLATE_CONTEXT_DIR=" ^ Filename.concat directory "context")))

let test_prompt_env_overrides_toml () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "prompts.toml" in
      write path
        "[agent]\nsystem_prompt_file = \"toml-system.md\"\nappend_system_prompt_file = \"toml-append.md\"\ncontext_dir = \"toml-context\"\n";
      let env =
        Array.append (environment_without config_env_names)
          (Array.of_list
             [ "BOILERPLATE_SYSTEM_PROMPT_FILE=env-system.md";
               "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE=env-append.md";
               "BOILERPLATE_CONTEXT_DIR=env-context" ])
      in
      let status, out, err = run_test_child ["--config-child"; path] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SYSTEM_PROMPT_FILE=env-system.md");
      assert (contains out "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE=env-append.md");
      assert (contains out "BOILERPLATE_CONTEXT_DIR=env-context");
      assert (not (contains out "toml-system.md"));
      assert (not (contains out "toml-append.md"));
      assert (not (contains out "toml-context")))

let test_config_path_selection () =
  with_temp_dir (fun directory ->
      let xdg = Filename.concat directory "xdg" in
      let home = Filename.concat directory "home" in
      Unix.mkdir xdg 0o755;
      Unix.mkdir home 0o755;
      let config_dir = Filename.concat xdg "boilerplate" in
      Unix.mkdir config_dir 0o755;
      write (Filename.concat config_dir "config.toml") "[agent\n";
      let base =
        environment_without (config_env_names @ ["XDG_CONFIG_HOME"; "HOME"])
      in
      let env entries = Array.append base (Array.of_list entries) in
      let status, _out, err =
        run_env_child
          (env
             [ "BOILERPLATE_CONFIG=";
               "XDG_CONFIG_HOME=" ^ xdg; "HOME=" ^ home ])
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let status, _out, err =
        run_env_child
          (env
             [ "BOILERPLATE_CONFIG=   ";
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
        = Some (Filename.concat (Filename.concat xdg "boilerplate") "config.toml"));
      Unix.putenv "XDG_CONFIG_HOME" "";
      assert
        (Config.default_path ()
        = Some (Filename.concat (Filename.concat home ".config/boilerplate") "config.toml")))

let test_subagent_depth_defaults () =
  let env = environment_without config_env_names in
  let status, out, err = run_test_child ["--depth-default-child"] env in
  assert (status = Unix.WEXITED 0);
  assert (err = "");
  assert (contains out "max_depth=1 depth=0")

let test_example_subagent_defaults () =
  let path = Test_support.project_file "boilerplate.example.toml" in
  let document = ok (Config.parse_file path) in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "BOILERPLATE_SUBAGENT_MAX_DEPTH" mappings = Some "1");
  assert (List.assoc_opt "BOILERPLATE_SUBAGENT_TIMEOUT" mappings = Some "600")

let test_example_terminal_color () =
  let path = Test_support.project_file "boilerplate.example.toml" in
  let document = ok (Config.parse_file path) in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "BOILERPLATE_COLOR" mappings = Some "auto");
  assert (List.assoc_opt "BOILERPLATE_SHOW_THINKING" mappings = Some "false")

let test_terminal_presentation_settings_apply () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "terminal.toml" in
      write path
        "[terminal]\ninput_prompt = \"you> \"\nagent_prefix = \"agent> \"\n";
      let status, out, err = run_config_child path in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_INPUT_PROMPT=you> ");
      assert (contains out "BOILERPLATE_AGENT_PREFIX=agent> "))

let test_example_prompt_settings_are_commented () =
  let path = Test_support.project_file "boilerplate.example.toml" in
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

let test_sandbox_env_file_environment_override () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "sandbox-env.toml" in
      write config "[sandbox]\nenv_file = \"toml.env\"\n";
      let status, out, err = run_config_child config in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SANDBOX_ENV_FILE=toml.env");
      let home = Filename.concat directory "home" in
      Unix.mkdir home 0o755;
      let env =
        Array.append (environment_without (config_env_names @ ["HOME"]))
          [| "BOILERPLATE_SANDBOX_ENV_FILE=~/env.env"; "HOME=" ^ home |]
      in
      let status, out, err = run_test_child ["--config-child"; config] env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert
        (contains out
           ("BOILERPLATE_SANDBOX_ENV_FILE=" ^ home ^ "/env.env"));
      assert (not (contains out "toml.env")))

let test_network_environment_precedence_and_default () =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "network.toml" in
      write config
        "[sandbox]\nnetwork = \"lan\"\nsecrets_mounts = [\"/tmp/config-secret\"]\n";
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_CONFIG=" ^ config;
             "BOILERPLATE_SANDBOX_NETWORK=PUBLIC";
             "BOILERPLATE_SANDBOX_SECRETS_MOUNTS=[\"/tmp/env-secret\"]" |]
      in
      let status, out, err = run_env_child env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SANDBOX_NETWORK=public");
      assert
        (contains out
           "BOILERPLATE_SANDBOX_SECRETS_MOUNTS=[\"/tmp/env-secret\"]");
      assert (not (contains out "/tmp/config-secret"));
      let empty = Filename.concat directory "empty-network.toml" in
      write empty "[sandbox]\n";
      let status, out, err = run_config_child empty in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "BOILERPLATE_SANDBOX_NETWORK=off");
      assert (contains out "BOILERPLATE_SANDBOX_SECRETS_MOUNTS=<unset>"))

let test_runtime_visibility_cli () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      let sessions = Filename.concat directory "sessions" in
      Unix.mkdir project 0o755;
      Unix.mkdir sessions 0o755;
      let config_secret = Test_support.project_file "README.md" in
      let cli_secret_one = Test_support.project_file "LICENSE" in
      let cli_secret_two = Test_support.project_file "dune-project" in
      let wrapper = Filename.concat directory "fake-sandbox" in
      write wrapper
        "#!/bin/sh\nprintf '%s\\n' \"$BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS\" > \"$VISIBILITY_LOG_DIR/ro.log\"\nprintf '%s\\n' \"$BOILERPLATE_SANDBOX_SECRETS_MOUNTS\" > \"$VISIBILITY_LOG_DIR/secrets.log\"\nprintf '%s\\n' \"$BOILERPLATE_SANDBOX_NETWORK\" > \"$VISIBILITY_LOG_DIR/network.log\"\nexit 0\n";
      Unix.chmod wrapper 0o755;
      let config = Filename.concat directory "visibility.toml" in
      write config
        (Printf.sprintf
           "[sandbox]\nwrapper = %S\nnetwork = \"lan\"\nsecrets_mounts = [%S]\n"
           wrapper config_secret);
      let env =
        Array.append (environment_without config_env_names)
          [| "VISIBILITY_LOG_DIR=" ^ directory |]
      in
      let status, out, err =
        run_command
          [ "--config"; config; "--project"; project; "--session-dir"; sessions;
            "new"; "demo"; "--network"; "PUBLIC"; "--secrets-mount";
            cli_secret_one; "--secrets-mount"; cli_secret_two ]
          env
      in
      assert (status = Unix.WEXITED 0);
      assert (out <> "");
      assert (err = "");
      let fields =
        header_fields (Filename.concat sessions "demo.jsonl")
      in
      assert (List.assoc_opt "network" fields = Some (`String "public"));
      let status, _out, err =
        run_command
          [ "--config"; config; "--project"; project; "--session-dir"; sessions;
            "--network"; "loop"; "--secrets-mount"; cli_secret_one;
            "--secrets-mount"; cli_secret_two; "shell"; "demo"; "true" ]
          env
      in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      let read_log name =
        let channel = open_in_bin (Filename.concat directory name) in
        Fun.protect
          ~finally:(fun () -> close_in channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let ro_log = read_log "ro.log" in
      assert (contains ro_log (Unix.realpath cli_secret_one));
      assert (contains ro_log (Unix.realpath cli_secret_two));
      assert (not (contains ro_log (Unix.realpath config_secret)));
      let secrets_log = read_log "secrets.log" in
      assert (contains secrets_log (Unix.realpath cli_secret_one));
      assert (contains secrets_log (Unix.realpath cli_secret_two));
      assert (not (contains secrets_log (Unix.realpath config_secret)));
      assert (read_log "network.log" = "loopback\n"))

let test_network_cli_validation_precedes_session () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let env =
        Array.append (environment_without config_env_names)
          [| "BOILERPLATE_CONFIG=" |]
      in
      let status, _out, err =
        run_command
          [ "--session-dir"; sessions; "--network"; "invalid"; "new"; "bad" ]
          env
      in
      assert (status = Unix.WEXITED 2);
      assert (contains err "invalid network policy");
      assert (not (Sys.file_exists sessions)))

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
             [ "BOILERPLATE_PROJECT_DIR=" ^ env_project;
               "BOILERPLATE_PROJECT_READ_ONLY=0" ])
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
             [ "BOILERPLATE_PROJECT_DIR=" ^ project;
               "BOILERPLATE_PROJECT_READ_ONLY=invalid" ])
      in
      let status, _out, err = run_command ["new"; "invalid-mode"] env in
      assert (status = Unix.WEXITED 1);
      assert (contains err "BOILERPLATE_PROJECT_READ_ONLY");
      let env_without_project =
        Array.append clean_env
          (Array.of_list ["BOILERPLATE_PROJECT_READ_ONLY=invalid"])
      in
      let status, _out, err =
        run_command ["new"; "invalid-mode-no-project"] env_without_project
      in
      assert (status = Unix.WEXITED 1);
      assert (contains err "BOILERPLATE_PROJECT_READ_ONLY");
      let status, _out, err =
        run_command ["--config"; config_path; "skills-list"] env_without_project
      in
      assert (status = Unix.WEXITED 1);
      assert (contains err "BOILERPLATE_PROJECT_READ_ONLY"))

let test_project_session_directory_relationships_allowed () =
  with_temp_dir (fun directory ->
      let sessions = Filename.concat directory "sessions" in
      let descendant = Filename.concat sessions "attached" in
      Unix.mkdir sessions 0o755;
      Unix.mkdir descendant 0o755;
      let clean_env = environment_without config_env_names in
      List.iter
        (fun (project, id) ->
          let status, _out, err =
            run_command
              ["--session-dir"; sessions; "--project"; project; "new"; id]
              clean_env
          in
          assert (status = Unix.WEXITED 0);
          assert (err = "");
          assert_header_project sessions id (Unix.realpath project) false)
        [sessions, "equal"; directory, "ancestor"; descendant, "descendant"])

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
              [| "BOILERPLATE_PROJECT_READ_ONLY=true" |]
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
        "#!/bin/sh\nprintf '%s\\n' \"$BOILERPLATE_PROJECT_DIR\" \"$BOILERPLATE_PROJECT_READ_ONLY\" > \"$PROJECT_ENV_LOG\"\n";
      Unix.chmod fake_bin 0o755;
      let env =
        Array.append (environment_without config_env_names)
          (Array.of_list
             [ "BOILERPLATE_BIN=" ^ fake_bin; "PROJECT_ENV_LOG=" ^ log ])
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
      assert (contains out "docs/cli.md");
      assert (contains out "--provider-model");
      assert (contains out "Per-command help is not provided"))
    [ "--help"; "-h" ]

let test_cli_cmdliner_regressions () =
  let env = environment_without config_env_names in
  List.iter
    (fun arguments ->
      let status, out, err = run_command arguments env in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      assert (contains out "usage:"))
    [ ["--help"; "run"]; ["run"; "--help"];
      ["-h"; "run"]; ["run"; "-h"] ];
  let status, _out, err =
    run_command
      ["run"; "--profile"; "one"; "--profile"; "two"; "session"; "hello"]
      env
  in
  assert (status = Unix.WEXITED 2);
  assert (contains err "cannot be repeated");
  let status, _out, err =
    run_command ["rpc"; "--provider-model"; "--models-path"; "x"] env
  in
  assert (status = Unix.WEXITED 2);
  assert (contains err "needs an argument");
  let status, _out, err = run_command ["rpc"; "--thinking"; "invalid"] env in
  assert (status = Unix.WEXITED 2);
  assert (contains err "thinking")

let test_cli_version () =
  let env = environment_without config_env_names in
  let status, out, err = run_command [ "--version" ] env in
  assert (status = Unix.WEXITED 0);
  assert (err = "");
  assert (String.trim out = Version.version);
  List.iter
    (fun arguments ->
      let status, out, err = run_command arguments env in
      assert (status <> Unix.WEXITED 0);
      assert (out = "");
      assert (not (contains err Version.version)))
    [ [ "run"; "--version" ]; [ "--version"; "run" ] ]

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
             [ "BOILERPLATE_BIN=" ^ fake_server; "RPC_REQUEST_LOG=" ^ request_log ])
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
    Array.append clean_env (Array.of_list [ "BOILERPLATE_COLOR=sometimes" ])
  in
  let status, _out, err = run_command [ "terminal" ] color_env in
  assert (status = Unix.WEXITED 1);
  assert (contains err "true/on/yes");
  assert (contains err "false/off/no");
  let thinking_env =
    Array.append clean_env (Array.of_list [ "BOILERPLATE_SHOW_THINKING=perhaps" ])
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
      assert (contains args "two words\n");
      let pager_value = "\"" ^ pager ^ "\" \"a\\q\"" in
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
      assert (contains args "a\\q\n"))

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

let test_validation_mappings () =
  let document =
    ok
      (Config.parse
         "[validation.lint]\nextensions=[\".txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\n[validation.warn]\nstdin=true\nblock=false\ntimeout_seconds=4\nextensions=[\".md\"]\ncommand=[\"/bin/cat\"]\n")
  in
  let mappings = ok (Config.mappings document) in
  let json = List.assoc "BOILERPLATE_VALIDATION" mappings in
  let rules = ok (Validation.parse_json (Yojson.Basic.from_string json)) in
  assert (List.length rules = 2);
  let lint = List.find (fun rule -> rule.Validation.name = "lint") rules in
  assert (not lint.Validation.stdin);
  assert lint.Validation.block;
  assert (lint.Validation.timeout_seconds = 30);
  let warn = List.find (fun rule -> rule.Validation.name = "warn") rules in
  assert warn.Validation.stdin;
  assert (not warn.Validation.block);
  assert (warn.Validation.timeout_seconds = 4);
  with_temp_dir (fun directory ->
      let home = Filename.concat directory "home" in
      Unix.mkdir home 0o755;
      with_env "HOME" home (fun () ->
          let document =
            ok
              (Config.parse
                 "[validation.lint]\nextensions=[\".txt\"]\ncommand=[\"~/bin/check\",\"{file}\"]\n")
          in
          let mappings = ok (Config.mappings document) in
          let json = List.assoc "BOILERPLATE_VALIDATION" mappings in
          let rules = ok (Validation.parse_json (Yojson.Basic.from_string json)) in
          assert
            ((List.hd rules).Validation.command
            = [ home ^ "/bin/check"; "{file}" ])))

let test_validation_config_errors () =
  let expect_parse_error fragment text =
    match Config.parse text with
    | Error error -> assert (contains error fragment)
    | Ok _ -> failwith ("expected parse error: " ^ fragment)
  in
  let expect_mapping_error fragment text =
    match Config.parse text with
    | Error error -> failwith ("unexpected parse error: " ^ error)
    | Ok document -> (
      match Config.mappings document with
      | Error error -> assert (contains error fragment)
      | Ok _ -> failwith ("expected mapping error: " ^ fragment))
  in
  expect_parse_error "validation table requires a name" "[validation]\n";
  expect_parse_error "empty validation table" "[validation.lint]\n";
  expect_parse_error "validation table must be"
    "[validation.lint.extra]\nextensions=[\".txt\"]\n";
  expect_parse_error "defined more than once"
    "[validation.lint]\nextensions=[\".txt\"]\n[validation.lint]\ncommand=[\"/bin/true\"]\n";
  expect_parse_error "duplicate key"
    "[validation.lint]\nextensions=[\".txt\"]\nextensions=[\".md\"]\n";
  expect_mapping_error "invalid validation rule name"
    "[validation.Bad_Name]\nextensions=[\".txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\n";
  expect_mapping_error "unknown configuration key"
    "[validation.lint]\nextensions=[\".txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\nextra=true\n";
  expect_mapping_error "must be a boolean"
    "[validation.lint]\nstdin=\"yes\"\nextensions=[\".txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\n";
  expect_mapping_error "positive integer"
    "[validation.lint]\ntimeout_seconds=0\nextensions=[\".txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\n";
  expect_mapping_error "extensions must not be empty"
    "[validation.lint]\nextensions=[]\ncommand=[\"/bin/true\",\"{file}\"]\n";
  expect_mapping_error "must start with '.'"
    "[validation.lint]\nextensions=[\"txt\"]\ncommand=[\"/bin/true\",\"{file}\"]\n";
  expect_mapping_error "command must not be empty"
    "[validation.lint]\nextensions=[\".txt\"]\ncommand=[]\n";
  expect_mapping_error "executable must not be empty"
    "[validation.lint]\nextensions=[\".txt\"]\ncommand=[\"  \",\"{file}\"]\n";
  expect_mapping_error "requires a {file} placeholder"
    "[validation.lint]\nextensions=[\".txt\"]\ncommand=[\"/bin/true\"]\n";
  expect_mapping_error "missing field extensions"
    "[validation.lint]\ncommand=[\"/bin/true\",\"{file}\"]\n";
  let secret = "secret-command-value" in
  let text =
    Printf.sprintf
      "[validation.lint]\nextensions=[\".txt\"]\ncommand=[\"%s\"]\n" secret
  in
  match Config.parse text with
  | Error error -> failwith ("unexpected parse error: " ^ error)
  | Ok document -> (
    match Config.mappings document with
    | Error error ->
      assert (contains error "requires a {file} placeholder");
      assert (not (contains error secret))
    | Ok _ -> failwith "command without a placeholder was accepted")

let test_subagent_mappings_and_errors () =
  let document =
    ok
      (Config.parse
         "[subagents.reviewer]\nprofile=\"routine\"\nthinking=\"high\"\ntools=[\"read_file\"]\nsystem_prompt_file=\"prompts/reviewer.md\"\n[subagents.no-tools]\ntools=[]\n")
  in
  let mappings = ok (Config.mappings document) in
  let json = List.assoc "BOILERPLATE_SUBAGENTS" mappings in
  let roles = ok (Subagent_role.parse_env json) in
  assert (List.length roles = 2);
  let reviewer =
    List.find (fun role -> role.Subagent_role.name = "reviewer") roles
  in
  assert (reviewer.Subagent_role.profile = Some "routine");
  assert (reviewer.Subagent_role.thinking = Some "high");
  assert (reviewer.Subagent_role.tools = Some ["read_file"]);
  let no_tools =
    List.find (fun role -> role.Subagent_role.name = "no-tools") roles
  in
  assert (no_tools.Subagent_role.tools = Some []);
  let expect_mapping_error fragment text =
    match Config.parse text with
    | Error error -> failwith ("unexpected parse error: " ^ error)
    | Ok document -> (
      match Config.mappings document with
      | Error error -> assert (contains error fragment)
      | Ok _ -> failwith ("expected mapping error: " ^ fragment))
  in
  expect_parse_error "subagents table requires a name" "[subagents]\n";
  expect_parse_error "empty subagent role table" "[subagents.reviewer]\n";
  expect_parse_error "subagent role table must be"
    "[subagents.reviewer.extra]\nprofile=\"routine\"\n";
  expect_parse_error "defined more than once"
    "[subagents.reviewer]\nprofile=\"routine\"\n[subagents.reviewer]\nthinking=\"low\"\n";
  expect_parse_error "duplicate key"
    "[subagents.reviewer]\nprofile=\"routine\"\nprofile=\"routine\"\n";
  expect_mapping_error "invalid subagent role name"
    "[subagents.Bad_Name]\nprofile=\"routine\"\n";
  expect_mapping_error "unknown configuration key"
    "[subagents.reviewer]\nprofile=\"routine\"\nextra=true\n";
  expect_mapping_error "profile must be a string"
    "[subagents.reviewer]\nprofile=1\n";
  expect_mapping_error "thinking must be a string"
    "[subagents.reviewer]\nthinking=true\n";
  expect_mapping_error "tools must be an array"
    "[subagents.reviewer]\ntools=\"read_file\"\n";
  expect_mapping_error "tools entries must not be empty"
    "[subagents.reviewer]\ntools=[\"\"]\n";
  expect_mapping_error "system_prompt_file must not be empty"
    "[subagents.reviewer]\nsystem_prompt_file=\"\"\n";
  let secret = "Invalid_Value" in
  match Config.parse ("[subagents.reviewer]\nprofile=\"" ^ secret ^ "\"\n") with
  | Error error -> failwith ("unexpected parse error: " ^ error)
  | Ok document -> (
    match Config.mappings document with
    | Error error ->
      assert (contains error "invalid profile");
      assert (not (contains error secret))
    | Ok _ -> failwith "invalid role profile was accepted")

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
    test_parse_toml_1_0_strings ();
    test_parse_toml_1_0_keys_and_arrays ();
    test_parse_rejects_unsupported_values ();
    test_parse_toml_1_0_named_tables_and_diagnostics ();
    test_mappings ();
    test_tilde_path_mappings ();
    test_auto_compact_mappings ();
    test_session_index_mappings ();
    test_session_index_rejects_excessive_recency_weight ();
    test_default_profile_selection ();
    test_profile_validation ();
    test_profile_name_config_boundaries ();
    test_validation_mappings ();
    test_validation_config_errors ();
    test_subagent_mappings_and_errors ();
    Test_support.run_isolated test_profile_apply;
    test_validation_apply_toml_and_absent ();
    test_validation_apply_env_precedence ();
    test_validation_apply_env_tilde ();
    test_validation_apply_empty ();
    test_validation_apply_rejects_malformed_env ();
    test_validation_apply_rejects_malformed_toml ();
    test_subagent_apply_toml_and_absent ();
    test_subagent_apply_empty_env_uses_toml ();
    test_subagent_apply_env_precedence ();
    test_subagent_apply_rejects_invalid_toml_with_valid_env ();
    test_subagent_apply_rejects_malformed_env ();
    test_subagent_apply_rejects_malformed_toml ();
    Test_support.run_isolated test_apply_and_cli;
    Test_support.run_isolated test_network_environment_precedence_and_default;
    Test_support.run_isolated test_runtime_visibility_cli;
    Test_support.run_isolated test_network_cli_validation_precedes_session;
    test_empty_mapped_values ();
    test_sandbox_env_file_environment_override ();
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
    test_project_session_directory_relationships_allowed ();
    test_default_project_is_cwd ();
    test_project_fork_and_import_cli ();
    test_project_rpc_server_inheritance ();
    test_terminal_style_color_decision ();
    test_cli_help ();
    test_cli_cmdliner_regressions ();
    test_cli_version ();
    test_cli_global_options_stop_at_prompt_words ();
    test_cli_duplicate_global_options ();
    test_cli_value_alias_errors ();
    test_cli_pager_shell_words ();
    test_cli_list_filters_invalid_ids ();
    Test_support.run_isolated test_default_path_precedence;
    print_endline "test_config: ok"
  end
