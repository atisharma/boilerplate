module Agent_loop = Boilerplate.Agent_loop
module Compaction = Boilerplate.Compaction
module Config = Boilerplate.Config
module Context = Boilerplate.Context
module Model = Boilerplate.Model
module Rpc = Boilerplate.Rpc
module Session = Boilerplate.Session
module Store = Boilerplate.Store
module Tool = Boilerplate.Tool
module Test_support = Test_support

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if Sys.is_directory path then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-thinking" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel text)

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

let occurrences text fragment =
  let length = String.length fragment in
  let rec loop index count =
    if index + length > String.length text then count
    else if String.sub text index length = fragment then
      loop (index + length) (count + 1)
    else loop (index + 1) count
  in
  loop 0 0

let text_block text = `Assoc ["type", `String "text"; "text", `String text]
let thinking_block text = `Assoc ["type", `String "thinking"; "thinking", `String text]
let reasoning_block text = `Assoc ["type", `String "reasoning"; "reasoning", `String text]

let response message =
  Yojson.Basic.to_string
    (`Assoc ["choices", `List [`Assoc ["message", message]]])

let write_registry ?(reasoning = true) ?(provider_name = "local")
    ?(base_url = "http://127.0.0.1:9/v1") ?(include_compat = true) directory
    required =
  let path = Filename.concat directory "models.json" in
  let compat_fields =
    if include_compat then
      ["compat",
       `Assoc ["requiresReasoningContentOnAssistantMessages", `Bool required]]
    else []
  in
  let model =
    `Assoc
      (["id", `String "model"; "reasoning", `Bool reasoning]
       @ compat_fields)
  in
  let provider =
    `Assoc ["baseUrl", `String base_url; "models", `List [model]]
  in
  write path
    (Yojson.Basic.to_string
       (`Assoc ["providers", `Assoc [provider_name, provider]]));
  path

let install_sequence directory responses =
  let response_dir = Filename.concat directory "responses" in
  let request_dir = Filename.concat directory "requests" in
  Unix.mkdir response_dir 0o755;
  Unix.mkdir request_dir 0o755;
  List.iteri
    (fun index response ->
      write (Filename.concat response_dir (Printf.sprintf "response-%d" (index + 1)))
        response)
    responses;
  let count = Filename.concat directory "count" in
  let curl = Filename.concat directory "fake-curl" in
  write curl
    "#!/bin/sh\n\
     out=\n\
     request=\n\
     while [ $# -gt 0 ]; do\n\
       case \"$1\" in\n\
         --output) out=$2; shift 2 ;;\n\
         --data-binary) request=$2; shift 2 ;;\n\
         *) shift ;;\n\
       esac\n\
     done\n\
     count=0\n\
     if [ -f \"$CURL_COUNT\" ]; then count=$(cat \"$CURL_COUNT\"); fi\n\
     count=$((count + 1))\n\
     printf '%s' \"$count\" > \"$CURL_COUNT\"\n\
     cp \"${request#@}\" \"$CURL_REQUEST_DIR/request-$count.json\"\n\
     cp \"$CURL_RESPONSE_DIR/response-$count\" \"$out\"\n";
  Unix.chmod curl 0o755;
  Unix.putenv "CURL" curl;
  Unix.putenv "CURL_COUNT" count;
  Unix.putenv "CURL_REQUEST_DIR" request_dir;
  Unix.putenv "CURL_RESPONSE_DIR" response_dir

let complete config =
  Model.complete_detailed ~on_text_delta:(fun _ -> ()) config ~messages:[] ~tools:[]

let test_non_streaming_reasoning_parsing () =
  with_temp_dir (fun directory ->
      let first =
        response
          (`Assoc
            ["role", `String "assistant";
             "content", `List [thinking_block "ignored"; text_block "answer"];
             "reasoning_content", `String "alias"])
      in
      let second =
        response
          (`Assoc
            ["role", `String "assistant"; "content", `String "answer";
             "reasoning", `String "reason"])
      in
      let third =
        response
          (`Assoc
            ["role", `String "assistant";
             "content",
             `List
               [thinking_block "block"; reasoning_block "reason";
                `Assoc
                  ["type", `String "redacted_thinking";
                   "data", `Assoc ["opaque", `Bool true]];
                text_block "answer"]])
      in
      let fourth =
        response
          (`Assoc
            ["role", `String "assistant"; "reasoning_content", `Int 42;
             "content",
             `List
               [`Assoc ["type", `String "thinking"; "thinking", `Int 7];
                text_block "safe"]])
      in
      let fifth =
        response
          (`Assoc
            ["role", `String "assistant"; "reasoning_content", `String "";
             "content", `List [thinking_block ""; text_block "safe"]])
      in
      install_sequence directory [first; second; third; fourth; fifth];
      let path = write_registry directory false in
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      let first_response = ok (complete config) in
      assert (first_response.Model.text = "answer");
      assert (first_response.Model.thinking = Some "alias");
      let second_response = ok (complete config) in
      assert (second_response.Model.thinking = Some "reason");
      let third_response = ok (complete config) in
      assert (third_response.Model.text = "answer");
      assert (third_response.Model.thinking = Some "blockreason");
      assert (not (contains (Option.value third_response.Model.thinking ~default:"") "opaque"));
      let fourth_response = ok (complete config) in
      assert (fourth_response.Model.text = "safe");
      assert (fourth_response.Model.thinking = None);
      let fifth_response = ok (complete config) in
      assert (fifth_response.Model.text = "safe");
      assert (fifth_response.Model.thinking = None))

let sse delta =
  "data: "
  ^ Yojson.Basic.to_string
      (`Assoc ["choices", `List [`Assoc ["delta", delta]]])
  ^ "\n\n"

let test_streaming_reasoning_callbacks () =
  with_temp_dir (fun directory ->
      let body =
        sse (`Assoc ["reasoning_content", `String "think"])
        ^ sse (`Assoc ["reasoning", `String "ing"])
        ^ sse
            (`Assoc
              ["content",
               `List [thinking_block "block"; text_block "answer"]])
        ^ sse
            (`Assoc
              ["content",
               `List
                 [`Assoc
                    ["type", `String "redacted_thinking";
                     "data", `Assoc ["opaque", `Bool true]];
                  text_block "!"]])
        ^ sse (`Assoc ["reasoning_content", `Int 42])
        ^ sse (`Assoc ["content", `String "done"])
        ^ "data: [DONE]\n"
      in
      install_sequence directory [body];
      let path = write_registry directory false in
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      let text_deltas = ref [] in
      let thinking_deltas = ref [] in
      let response =
        ok
          (Model.complete_detailed
             ~on_text_delta:(fun delta -> text_deltas := delta :: !text_deltas)
             ~on_thinking_delta:(fun delta ->
               thinking_deltas := delta :: !thinking_deltas)
             config ~messages:[] ~tools:[])
      in
      assert (response.Model.text = "answer!done");
      assert (List.rev !text_deltas = ["answer"; "!"; "done"]);
      assert (response.Model.thinking = Some "thinkingblock");
      assert (List.rev !thinking_deltas = ["think"; "ing"; "block"]))

let tool_capability =
  { Agent_loop.schemas = [];
    execute_detailed =
      (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
        Ok
          ({ Tool.stdout = "tool output"; stderr = ""; exit_code = 0;
             truncated = false },
           None));
    output_text = (fun _ -> "tool output") }

let run_replay_case required =
  with_temp_dir (fun directory ->
      let path = write_registry directory required in
      let loaded =
        ok (Model.load_selected ~path ~provider_model:"local/model" ())
      in
      let tool_response =
        response
          (`Assoc
            ["role", `String "assistant"; "content", `String "";
             "reasoning_content", `String "tool thought";
             "tool_calls",
             `List
               [`Assoc
                 ["id", `String "call"; "type", `String "function";
                  "function",
                  `Assoc
                    ["name", `String "shell";
                     "arguments", `String "{\"command\":\"true\"}"]]]])
      in
      let final_response =
        response
          (`Assoc
            ["role", `String "assistant"; "content", `String "done";
             "reasoning", `String "final thought"])
      in
      install_sequence directory [tool_response; final_response];
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id:"demo" ~cwd:"/tmp/work") in
      let thinking_deltas = ref [] in
      let run =
        ok
          (Agent_loop.run_tools_with_thinking_callback
             ~on_thinking_delta:(fun delta ->
               thinking_deltas := delta :: !thinking_deltas)
             ~system_prompt:"" ~metadata:None ~model:loaded.Model.capability ~store
             ~tools:tool_capability ~provider_model:"local/model" ~models_path:path
             ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ())
             ~id:"demo" ~prompt:"go" ~max_turns:3)
      in
      assert (run.Agent_loop.reply = Some "done");
      assert (List.rev !thinking_deltas = ["tool thought"; "final thought"]);
      let request_dir = Filename.concat directory "requests" in
      let second_request =
        read (Filename.concat request_dir "request-2.json")
      in
      assert (contains second_request "\"reasoning_content\":\"tool thought\"");
      ignore required;
      let durable = read (Store.session_path directory "demo") in
      assert (contains durable "\"reasoning_content\":\"tool thought\"");
      assert (contains durable "\"reasoning_content\":\"final thought\"");
      let session = ok (store.read ~id:"demo") in
      let messages = ok (Context.messages session) in
      let assistant_thinking =
        messages
        |> List.filter (fun message -> message.Context.role = "assistant")
        |> List.map (fun message -> message.Context.thinking)
      in
      assert (assistant_thinking = [Some "tool thought"; Some "final thought"]))

let test_model_dependent_replay () =
  run_replay_case true;
  run_replay_case false

let request_with_loaded loaded messages =
  ok
    (Model.request_json
       ~request_fields:loaded.Model.effective.request_fields
       ~replay_thinking:loaded.Model.effective.replay_thinking
       ~empty_reasoning_content:loaded.Model.effective.empty_reasoning_content
       loaded.Model.capability.Model.config messages [])

let test_reasoning_replay_and_empty_field () =
  with_temp_dir (fun directory ->
      let assistant ?(thinking = None) text =
        { Context.role = "assistant";
          content = `List [text_block text];
          tool_call_id = None; tool_name = None; tool_calls = [];
          details = None; thinking }
      in
      let request ~required ?(provider_name = "local")
          ?(base_url = "http://127.0.0.1:9/v1") ?(include_compat = true)
          ?(reasoning = true) msg =
        let path =
          write_registry ~reasoning ~provider_name ~base_url ~include_compat
            directory required
        in
        let loaded =
          ok
            (Model.load_selected ~path
               ~provider_model:(provider_name ^ "/model") ())
        in
        Yojson.Basic.to_string (request_with_loaded loaded [msg])
      in
      let no_thinking = assistant "answer" in
      let thought = assistant ~thinking:(Some "old thought") "answer" in
      let without_replay = request ~required:false no_thinking in
      assert (not (contains without_replay "reasoning_content"));
      assert
        (contains (request ~required:false thought)
           "\"reasoning_content\":\"old thought\"");
      assert
        (contains (request ~required:true no_thinking)
           "\"reasoning_content\":\"\"");
      assert
        (contains (request ~required:true thought)
           "\"reasoning_content\":\"old thought\"");
      assert
        (contains
           (request ~required:false ~provider_name:"deepseek"
              ~include_compat:false no_thinking)
           "\"reasoning_content\":\"\"");
      assert
        (not
           (contains
              (request ~required:false ~provider_name:"deepseek" no_thinking)
              "reasoning_content"));
      assert
        (contains
           (request ~required:false ~base_url:"http://127.0.0.1/deepseek.com/v1"
              ~include_compat:false no_thinking)
           "\"reasoning_content\":\"\"");
      assert
        (not
           (contains
              (request ~required:false ~reasoning:false thought)
              "reasoning_content"));
      assert
        (not
           (contains
              (request ~required:true ~reasoning:false no_thinking)
              "reasoning_content")))

let main_exe () =
  Unix.realpath
    (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")

let read_channel channel =
  let buffer = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  Buffer.contents buffer

let get_messages directory path id =
  Unix.putenv "BOILERPLATE_BIN" (main_exe ());
  let connection =
    ok
      (Rpc.open_connection ~session_dir:directory ~id ~provider_model:"local/model"
         ~models_path:path)
  in
  ok
    (Rpc.send_request connection
       (`Assoc ["id", `String "messages"; "type", `String "get_messages"]));
  let rec read_messages acc =
    match ok (Rpc.read_line connection) with
    | None -> failwith "RPC closed before get_messages response"
    | Some line ->
      if contains line "\"command\":\"get_messages\"" then
        List.rev (line :: acc)
      else read_messages (line :: acc)
  in
  let output = String.concat "\n" (read_messages []) in
  ok (Rpc.close_connection connection);
  output

let raw_message id parent_id role text reasoning =
  `Assoc
    ["type", `String "message"; "id", `String id;
     "parentId", (match parent_id with Some parent -> `String parent | None -> `Null);
     "timestamp", `String "2026-12-22T00:00:00.000Z";
     "message",
     `Assoc
       (["role", `String role; "content", `String text]
        @ (match reasoning with
           | Some reasoning -> ["reasoning_content", `String reasoning]
           | None -> []))]

let write_raw_session directory id entries =
  let _ = ok (Store.create ~session_dir:directory ~id ~cwd:"/tmp/work") in
  let header =
    Session.header_json ~id ~cwd:"/tmp/work"
      ~timestamp:"2026-12-22T00:00:00.000Z" ()
  in
  write (Store.session_path directory id)
    (String.concat "\n"
       (List.map Yojson.Basic.to_string (header :: entries))
     ^ "\n")

let test_context_edit_drops_reasoning () =
  with_temp_dir (fun directory ->
      let path = write_registry directory true in
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id:"demo" ~cwd:"/tmp/work") in
      let _, assistant_id =
        ok
          (store.append_turn_with_thinking_unlocked ~id:"demo" ~prompt:"before"
             ~reply:"old answer" ~thinking:(Some "old thought"))
      in
      let _ =
        ok (store.append_message ~id:"demo" ~role:"user" ~text:"next")
      in
      let _ =
        ok
          (store.append_context_edit ~id:"demo" ~target_id:assistant_id
             ~replacement:
               (`Assoc
                 ["content", `String "edited answer";
                  "reasoning_content", `String "replacement thought"]))
      in
      let session = ok (store.read ~id:"demo") in
      let messages = ok (Context.messages session) in
      let assistant =
        List.find (fun message -> message.Context.role = "assistant") messages
      in
      assert (assistant.Context.thinking = None);
      assert
        (contains (Yojson.Basic.to_string assistant.Context.content) "edited answer");
      let messages_output = get_messages directory path "demo" in
      assert (not (contains messages_output "old thought"));
      assert (not (contains messages_output "replacement thought"));
      assert (not (contains messages_output "reasoning_content"));
      let plan = ok (Compaction.plan session ~keep_user_turns:0) in
      assert (not (contains plan.Compaction.summary "old thought"));
      assert (contains plan.Compaction.summary "edited answer");
      install_sequence directory
        [response (`Assoc ["role", `String "assistant"; "content", `String "ok"])];
      let loaded =
        ok (Model.load_selected ~path ~provider_model:"local/model" ())
      in
      let _ =
        ok
          (loaded.Model.capability.Model.complete_detailed
             ~on_text_delta:(fun _ -> ()) ~messages ~tools:[])
      in
      let request =
        read (Filename.concat (Filename.concat directory "requests") "request-1.json")
      in
      assert (contains request "edited answer");
      assert (not (contains request "old thought"));
      assert (not (contains request "replacement thought"));
      assert (contains request "\"reasoning_content\":\"\""))

let test_opaque_blocks_are_not_replayed () =
  with_temp_dir (fun directory ->
      let path = write_registry directory true in
      install_sequence directory
        [response (`Assoc ["role", `String "assistant"; "content", `String "ok"])];
      let loaded =
        ok (Model.load_selected ~path ~provider_model:"local/model" ())
      in
      let message =
        { Context.role = "assistant";
          content =
            `List
              [`Assoc
                 ["type", `String "redacted_thinking";
                  "data", `Assoc ["signature", `String "opaque-signature"]];
               text_block "answer"];
          tool_call_id = None; tool_name = None; tool_calls = []; details = None;
          thinking = None }
      in
      let _ =
        ok
          (loaded.Model.capability.Model.complete_detailed
             ~on_text_delta:(fun _ -> ()) ~messages:[message] ~tools:[])
      in
      let request =
        read (Filename.concat (Filename.concat directory "requests") "request-1.json")
      in
      assert (contains request "answer");
      assert (not (contains request "opaque"));
      assert (not (contains request "redacted_thinking"));
      assert (contains request "\"reasoning_content\":\"\""))

let test_store_reasoning_consistency () =
  with_temp_dir (fun directory ->
      let store = Store.jsonl ~session_dir:directory in
      let _ = ok (store.create ~id:"demo" ~cwd:"/tmp/work") in
      (match
         store.append_message_with_thinking_unlocked ~id:"demo" ~role:"user"
           ~text:"not assistant" ~thinking:(Some "secret")
       with
       | Error error -> assert (contains error "only supported on assistant")
       | Ok _ -> failwith "non-assistant reasoning was accepted");
      let _ =
        ok
          (store.append_message_with_thinking_unlocked ~id:"demo" ~role:"assistant"
             ~text:"empty" ~thinking:(Some ""))
      in
      let session = ok (store.read ~id:"demo") in
      let messages = ok (Context.messages session) in
      assert ((List.hd messages).Context.thinking = None);
      assert (not (contains (read (Store.session_path directory "demo")) "reasoning_content")))

let test_rpc_non_assistant_reasoning_is_hidden () =
  with_temp_dir (fun directory ->
      let path = write_registry directory false in
      write_raw_session directory "demo"
        [raw_message "user" None "user" "hello" (Some "user secret")];
      let output = get_messages directory path "demo" in
      assert (contains output "hello");
      assert (not (contains output "user secret"));
      assert (not (contains output "reasoning_content")))

let test_rpc_thinking_events_and_messages () =
  with_temp_dir (fun directory ->
      let path = write_registry directory false in
      let body =
        sse (`Assoc ["reasoning_content", `String "secret"])
        ^ sse (`Assoc ["content", `String "answer"])
        ^ "data: [DONE]\n"
      in
      install_sequence directory [body];
      let _ = ok (Store.create ~session_dir:directory ~id:"demo" ~cwd:"/tmp/work") in
      Unix.putenv "BOILERPLATE_BIN" (main_exe ());
      let lines = ref [] in
      let output =
        ok
          (Rpc.client_with_callback
             ~on_line:(fun line -> lines := line :: !lines)
             ~session_dir:directory ~id:"demo" ~provider_model:"local/model"
             ~models_path:path ~prompt:"hello")
      in
      assert (contains output "\"type\":\"thinking_update\"");
      assert (contains output "\"text\":\"secret\"");
      let answer_updates =
        List.filter
          (fun line -> contains line "\"type\":\"message_update\"")
          (List.rev !lines)
      in
      assert (answer_updates <> []);
      assert
        (List.for_all (fun line -> not (contains line "secret")) answer_updates);
      assert (contains output "\"type\":\"message_end\"");
      let messages_output = get_messages directory path "demo" in
      assert (contains messages_output "\"reasoning_content\":\"secret\""))

let run_terminal ~color ~show_thinking ~arguments ~input =
  let directory = Filename.temp_file "boilerplate-terminal" "" in
  Sys.remove directory;
  Unix.mkdir directory 0o755;
  Fun.protect
    ~finally:(fun () -> remove_tree directory)
    (fun () ->
      let server = Filename.concat directory "fake-rpc" in
      write server
        "#!/bin/sh\n\
         while IFS= read -r line; do\n\
           case \"$line\" in\n\
             *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionName\":\"demo\"}}' ;;\n\
             *prompt*) printf '%s\\n' \
             '{\"type\":\"thinking_update\",\"text\":\"secret\"}' \
             '{\"type\":\"message_update\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"answer\"}]}}' \
             '{\"type\":\"message_end\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"answer\"}]}}' \
             '{\"type\":\"agent_settled\",\"aborted\":false}' ;;\n\
           esac\n\
         done\n";
      Unix.chmod server 0o755;
      let config = Filename.concat directory "models.json" in
      write config "{}";
      let environment =
        Array.append (Unix.environment ())
          [| "BOILERPLATE_BIN=" ^ server;
             "BOILERPLATE_COLOR=" ^ color;
             "BOILERPLATE_SHOW_THINKING=" ^ string_of_bool show_thinking |]
      in
      let arguments =
        Array.of_list
          ([main_exe (); "terminal"; "--session-dir"; directory; "--id"; "demo";
            "--provider-model"; "local/model"; "--models-path"; config]
           @ arguments)
      in
      let stdout, stdin, stderr =
        Unix.open_process_args_full (main_exe ()) arguments environment
      in
      output_string stdin input;
      close_out stdin;
      let out = read_channel stdout in
      let err = read_channel stderr in
      let status = Unix.close_process_full (stdout, stdin, stderr) in
      assert (status = Unix.WEXITED 0);
      assert (err = "");
      out)

let test_terminal_thinking_display () =
  let off =
    run_terminal ~color:"never" ~show_thinking:false ~arguments:[]
      ~input:"hello\n/quit\n"
  in
  assert (not (contains off "secret"));
  assert (not (contains off "thinking>"));
  let on =
    run_terminal ~color:"never" ~show_thinking:true ~arguments:[]
      ~input:"hello\n/quit\n"
  in
  assert (contains on "thinking> secret");
  assert (occurrences on "answer" = 1);
  let toggled =
    run_terminal ~color:"never" ~show_thinking:false ~arguments:[]
      ~input:"/help\n/thinking on\nhello\n/thinking off\nhello\n/quit\n"
  in
  assert (contains toggled "/thinking on|off");
  assert (occurrences toggled "thinking> secret" = 1);
  assert (occurrences toggled "answer" = 2)

let terminal_conflict arguments =
  with_temp_dir (fun directory ->
      let config = Filename.concat directory "models.json" in
      write config "{}";
      let argv =
        Array.of_list
          ([main_exe (); "terminal"; "--session-dir"; directory; "--id"; "demo";
            "--provider-model"; "local/model"; "--models-path"; config]
           @ arguments)
      in
      let environment =
        Array.append (Unix.environment ()) [|"BOILERPLATE_COLOR=never"|]
      in
      let stdout, stdin, stderr =
        Unix.open_process_args_full (main_exe ()) argv environment
      in
      close_out stdin;
      let _ = read_channel stdout in
      let error = read_channel stderr in
      let status = Unix.close_process_full (stdout, stdin, stderr) in
      status, error)

let test_terminal_cli_flags_and_style () =
  let cli_on =
    run_terminal ~color:"never" ~show_thinking:false
      ~arguments:["--show-thinking"] ~input:"hello\n/quit\n"
  in
  assert (contains cli_on "thinking> secret");
  let cli_off =
    run_terminal ~color:"never" ~show_thinking:true
      ~arguments:["--hide-thinking"] ~input:"hello\n/quit\n"
  in
  assert (not (contains cli_off "secret"));
  let styled =
    run_terminal ~color:"always" ~show_thinking:true ~arguments:[]
      ~input:"hello\n/quit\n"
  in
  assert (contains styled "\027[2;35m");
  assert (contains styled "thinking> secret");
  List.iter
    (fun (arguments, message) ->
      let status, error = terminal_conflict arguments in
      assert (status = Unix.WEXITED 2);
      assert (contains error message))
    [ (["--show-thinking"; "--show-thinking"], "cannot be repeated");
      (["--show-thinking"; "--hide-thinking"],
       "duplicate terminal thinking option") ]

let test_terminal_config_mapping () =
  let document = ok (Config.parse "[terminal]\nshow_thinking = true\n") in
  let mappings = ok (Config.mappings document) in
  assert (List.assoc_opt "BOILERPLATE_SHOW_THINKING" mappings = Some "true")

let () =
  Test_support.run_tests
    [test_non_streaming_reasoning_parsing; test_streaming_reasoning_callbacks;
     test_model_dependent_replay; test_reasoning_replay_and_empty_field;
     test_context_edit_drops_reasoning;
     test_opaque_blocks_are_not_replayed; test_store_reasoning_consistency;
     test_rpc_non_assistant_reasoning_is_hidden; test_rpc_thinking_events_and_messages;
     test_terminal_thinking_display; test_terminal_cli_flags_and_style;
     test_terminal_config_mapping];
  print_endline "test_thinking: ok"
