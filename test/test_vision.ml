module Image = Boilerplate.Image
module Model = Boilerplate.Model
module Context = Boilerplate.Context
module Store = Boilerplate.Store
module Session = Boilerplate.Session
module Tools = Boilerplate.Tools
module Tool = Boilerplate.Tool
module Agent_loop = Boilerplate.Agent_loop
module Test_support = Test_support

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
  let path = Filename.temp_file "boilerplate-vision-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel text)

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv name (match previous with Some value -> value | None -> ""))
    f

let read_file path =
  let channel = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
      really_input_string channel (in_channel_length channel))

let png_raw = "\137PNG\013\010\026\010vision-pixel"
let png_image = ok (Image.validate ~mime_type:"image/png" ~data:(Image.encode_base64 png_raw))

let config ?(context_window = None) supports_images =
  { Model.provider = "local"; model_id = "model";
    base_url = "http://127.0.0.1:9/v1"; host = "127.0.0.1"; port = 9;
    addresses = ["127.0.0.1"]; api_key = None; context_window;
    supports_images }

let response ?(text = "") calls =
  { Model.text; thinking = None; tool_calls = calls; usage = Model.empty_usage; finish_reason = None }

let call ?arguments path =
  let arguments =
    match arguments with
    | Some arguments -> arguments
    | None -> `Assoc ["path", `String path]
  in
  { Model.id = "view-1"; name = "view_image"; arguments }

let model_capability ?context_window ~supports_images ~responses ~requests () =
  let config = config ?context_window supports_images in
  let complete_detailed ~on_text_delta ~messages ~tools =
    match Model.request_json config messages tools with
    | Error error -> Error error
    | Ok request ->
      requests := (messages, request) :: !requests;
      (match !responses with
       | [] -> failwith "unexpected model turn"
       | next :: rest ->
         responses := rest;
         if next.Model.text <> "" then on_text_delta next.Model.text;
         Ok next)
  in
  let complete_detailed_with_thinking ~on_thinking_delta ~on_text_delta ~messages ~tools =
    match complete_detailed ~on_text_delta ~messages ~tools with
    | Error error -> Error error
    | Ok next ->
      (match next.Model.thinking with
       | Some thinking when thinking <> "" -> on_thinking_delta thinking
       | _ -> ());
      Ok next
  in
  { Model.config = config;
    complete = (fun ~messages:_ -> Error "unexpected complete");
    complete_detailed; complete_detailed_with_thinking }

let tools_capability () =
  { Agent_loop.schemas = Tools.schemas;
    execute_detailed =
      (fun ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
        Error "view_image must not reach ordinary tool dispatch");
    output_text = Tools.output_text }

let run_view_case ?(id = "vision") ?(contents = png_raw) ?tools ?tool_call
    directory ~supports_images ~path =
  let store = Store.jsonl ~session_dir:directory in
  let _ = ok (store.create ~id ~cwd:directory) in
  let workspace = Store.workspace_path directory id in
  write (Filename.concat workspace "pixel.png") contents;
  let tool_call = match tool_call with Some value -> value | None -> call path in
  let responses = ref [response [tool_call]; response ~text:"done" []] in
  let requests = ref [] in
  let model = model_capability ~supports_images ~responses ~requests () in
  let tools = match tools with Some value -> value | None -> tools_capability () in
  let summaries = ref [] in
  let run =
    ok
      (Agent_loop.run_tools_with_system_prompt ~system_prompt:"" ~model ~store
         ~tools ~provider_model:"local/model"
         ~models_path:"unused.json" ~on_text_delta:(fun _ -> ())
         ~on_tool_result:(fun (_, _, _, summary) -> summaries := summary :: !summaries)
         ~id ~prompt:"look" ~max_turns:5)
  in
  let session = ok (store.read ~id) in
  run, List.rev !requests, session, List.rev !summaries

let test_view_image_success () =
  with_temp_dir (fun directory ->
      let run, requests, session, summaries = run_view_case directory ~supports_images:true ~path:"pixel.png" in
      assert (run.Agent_loop.reply = Some "done");
      assert (run.Agent_loop.error = None);
      assert (List.length requests = 2);
      let second_messages, second_request = List.nth requests 1 in
      assert (List.map (fun message -> message.Context.role) second_messages
              = ["user"; "assistant"; "toolResult"; "user"]);
      let request_text = Yojson.Basic.to_string second_request in
      assert (contains request_text "\"type\":\"image_url\"");
      assert (contains request_text "data:image/png;base64,");
      assert (contains request_text "Image loaded from pixel.png");
      assert (summaries = [Some "view_image path=\"pixel.png\" (ok)"]);
      let messages = ok (Context.messages session) in
      assert (List.map (fun message -> message.Context.role) messages
              = ["user"; "assistant"; "toolResult"; "user"; "assistant"]);
      let image_message = List.nth messages 3 in
      assert (contains (Yojson.Basic.to_string image_message.Context.content)
                "\"type\":\"image\"");
      let raw = read_file (Store.session_path directory "vision") in
      assert (contains raw "\"isError\":false");
      assert (contains raw png_image.Image.data))

let test_view_image_failures () =
  with_temp_dir (fun directory ->
      let run_case ?contents ?tools ?tool_call name ~supports_images path =
        let directory = Filename.concat directory name in
        Unix.mkdir directory 0o755;
        run_view_case ?contents ?tools ?tool_call directory ~supports_images ~path
      in
      let _, requests, session, summaries = run_case "missing" ~supports_images:true "missing.png" in
      assert (List.length requests = 2);
      assert (summaries = [Some "view_image path=\"missing.png\" (exit 1)"]);
      let messages = ok (Context.messages session) in
      assert (List.map (fun message -> message.Context.role) messages
              = ["user"; "assistant"; "toolResult"; "assistant"]);
      let raw =
        read_file (Store.session_path (Filename.concat directory "missing") "vision")
      in
      assert (contains raw "missing.png");
      assert (contains raw "\"isError\":true");
      let _, _, _, unsupported_summaries =
        run_case "unsupported" ~supports_images:false "pixel.png"
      in
      assert (unsupported_summaries = [Some "view_image path=\"pixel.png\" (exit 1)"]);
      let unsupported_raw =
        read_file (Store.session_path (Filename.concat directory "unsupported") "vision")
      in
      assert (contains unsupported_raw "does not support image input");
      assert (not (contains unsupported_raw "\"type\":\"image\""));
      let _, _, traversal_session, _ = run_case "traversal" ~supports_images:true "../pixel.png" in
      let traversal_raw =
        read_file (Store.session_path (Filename.concat directory "traversal") "vision")
      in
      assert (contains traversal_raw "traversal");
      assert (List.length (ok (Context.messages traversal_session)) = 4);
      let _, _, invalid_path_session, invalid_path_summaries =
        run_case
          ~tool_call:(call ~arguments:(`Assoc ["path", `Int 1]) "ignored")
          "invalid-path" ~supports_images:true "ignored"
      in
      let invalid_path_raw =
        read_file (Store.session_path (Filename.concat directory "invalid-path") "vision")
      in
      assert (contains invalid_path_raw "path must be a string");
      assert (invalid_path_summaries = [None]);
      assert (List.length (ok (Context.messages invalid_path_session)) = 4);
      let _, _, absolute_session, _ =
        run_case "absolute" ~supports_images:true "/tmp/pixel.png"
      in
      let absolute_raw =
        read_file (Store.session_path (Filename.concat directory "absolute") "vision")
      in
      assert (contains absolute_raw "relative path");
      assert (List.length (ok (Context.messages absolute_session)) = 4);
      let _, _, invalid_session, invalid_summaries =
        run_case "invalid" ~contents:"not an image" ~supports_images:true "pixel.png"
      in
      let invalid_raw =
        read_file (Store.session_path (Filename.concat directory "invalid") "vision")
      in
      assert (contains invalid_raw "unsupported image format");
      assert (invalid_summaries = [Some "view_image path=\"pixel.png\" (exit 1)"]);
      assert (List.length (ok (Context.messages invalid_session)) = 4))

let test_view_image_nested_session_guard () =
  with_temp_dir (fun directory ->
      let project = directory in
      let sessions = Filename.concat project "sessions" in
      Unix.mkdir sessions 0o755;
      write (Filename.concat project "visible.png") png_raw;
      write (Filename.concat sessions "secret.png") png_raw;
      with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
        with_env "BOILERPLATE_PROJECT_DEFAULT" (Some "true") (fun () ->
          with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "false") (fun () ->
            let _, _, _, secret_summaries =
              run_view_case ~id:"secret" sessions ~supports_images:true
                ~path:"sessions/secret.png"
            in
            assert
              (secret_summaries
               = [Some "view_image path=\"sessions/secret.png\" (exit 1)"]);
            let raw = read_file (Store.session_path sessions "secret") in
            assert (contains raw "image path is inside the session directory");
            let _, _, _, visible_summaries =
              run_view_case ~id:"visible" sessions ~supports_images:true
                ~path:"visible.png"
            in
            assert
              (visible_summaries
               = [Some "view_image path=\"visible.png\" (ok)"])))))

let test_view_image_allowlist () =
  with_temp_dir (fun directory ->
      let excluded_dir = Filename.concat directory "excluded" in
      Unix.mkdir excluded_dir 0o755;
      let excluded = ok (Tools.subagent_capability ~tools:["shell"]) in
      let _, _, excluded_session, excluded_summaries =
        run_view_case ~tools:excluded excluded_dir ~supports_images:true ~path:"pixel.png"
      in
      assert (excluded_summaries = [Some "view_image path=\"pixel.png\" (exit 125)"]);
      let excluded_messages = ok (Context.messages excluded_session) in
      assert (List.map (fun message -> message.Context.role) excluded_messages
              = ["user"; "assistant"; "toolResult"; "assistant"]);
      let excluded_raw =
        read_file (Store.session_path excluded_dir "vision")
      in
      assert (contains excluded_raw "subagent tool is not allowed: view_image");
      assert (not (contains excluded_raw "\"type\":\"image\""));
      let allowed_dir = Filename.concat directory "allowed" in
      Unix.mkdir allowed_dir 0o755;
      let allowed = ok (Tools.subagent_capability ~tools:["view_image"]) in
      let _, _, allowed_session, allowed_summaries =
        run_view_case ~tools:allowed allowed_dir ~supports_images:true ~path:"pixel.png"
      in
      assert (allowed_summaries = [Some "view_image path=\"pixel.png\" (ok)"]);
      let allowed_messages = ok (Context.messages allowed_session) in
      assert (List.length allowed_messages = 5);
      assert (contains (Yojson.Basic.to_string (List.nth allowed_messages 3).Context.content)
                "\"type\":\"image\""))

let test_compact_context_allowlist () =
  with_temp_dir (fun directory ->
      let compact_call =
        { Model.id = "compact-1"; name = "compact_context"; arguments = `Assoc [] }
      in
      let excluded_dir = Filename.concat directory "excluded" in
      Unix.mkdir excluded_dir 0o755;
      let excluded = ok (Tools.subagent_capability ~tools:["shell"]) in
      let _, _, excluded_session, excluded_summaries =
        run_view_case ~tools:excluded ~tool_call:compact_call excluded_dir
          ~supports_images:true ~path:"look"
      in
      assert (excluded_summaries = [Some "compact_context keep_user_turns=1 (exit 125)"]);
      let excluded_raw = read_file (Store.session_path excluded_dir "vision") in
      assert (contains excluded_raw "subagent tool is not allowed: compact_context");
      assert (List.length (ok (Context.messages excluded_session)) = 4);
      let allowed_dir = Filename.concat directory "allowed" in
      Unix.mkdir allowed_dir 0o755;
      let allowed = ok (Tools.subagent_capability ~tools:["compact_context"]) in
      let _, _, allowed_session, allowed_summaries =
        run_view_case ~tools:allowed ~tool_call:compact_call allowed_dir
          ~supports_images:true ~path:"look"
      in
      assert (allowed_summaries = [Some "compact_context keep_user_turns=1 (exit 1)"]);
      let allowed_raw = read_file (Store.session_path allowed_dir "vision") in
      assert (contains allowed_raw "nothing to compact");
      assert (List.length (ok (Context.messages allowed_session)) = 4))

let test_text_only_history_rejected_before_compaction () =
  Unix.putenv "BOILERPLATE_AUTO_COMPACT" "true";
  Unix.putenv "BOILERPLATE_AUTO_COMPACT_PERCENT" "1";
  Unix.putenv "BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS" "0";
  with_temp_dir (fun directory ->
      let run_case name use_tools =
        let directory = Filename.concat directory name in
        Unix.mkdir directory 0o755;
        let id = "history" in
        let store = Store.jsonl ~session_dir:directory in
        let _ = ok (store.create ~id ~cwd:directory) in
        let content = Image.make_user_content ~text:"look" [png_image] in
        let _ = ok (store.append_message_content_unlocked ~id ~role:"user" ~content) in
        let _ = ok (store.append_message ~id ~role:"assistant" ~text:"answer") in
        let _ = ok (store.append_message ~id ~role:"user" ~text:"next") in
        let path = Store.session_path directory id in
        let before = read_file path in
        let responses = ref [response ~text:"unexpected" []] in
        let requests = ref [] in
        let model =
          model_capability ~context_window:(Some 1) ~supports_images:false
            ~responses ~requests ()
        in
        let compactions = ref 0 in
        let error =
          if use_tools then
            let run =
              ok
                (Agent_loop.run_tools_with_thinking_and_compaction_callbacks
                   ~on_thinking_delta:(fun _ -> ())
                   ~on_context_compacted:(fun _ -> incr compactions)
                   ~system_prompt:"" ~metadata:None ~model ~store
                   ~tools:(tools_capability ()) ~provider_model:"local/model"
                   ~models_path:"unused.json" ~on_text_delta:(fun _ -> ())
                   ~on_tool_result:(fun _ -> ()) ~id ~prompt:"new" ~max_turns:3)
            in
            run.Agent_loop.error
          else
            match Agent_loop.run_chat ~model ~store ~id ~prompt:"new" with
            | Error error -> Some error
            | Ok _ -> None
        in
        assert (contains (Option.get error) "does not support image input");
        assert (read_file path = before);
        assert (!compactions = 0);
        let session = ok (store.read ~id) in
        assert (not (List.exists (fun entry -> entry.Session.kind = "compaction")
                       session.Session.entries))
      in
      run_case "chat" false;
      run_case "tools" true)

let test_view_image_schema_and_summary () =
  let names =
    List.filter_map
      (fun schema ->
        match Boilerplate.Util.field "function" schema with
        | Some function_json -> Boilerplate.Util.string_field "name" function_json
        | None -> None)
      Tools.schemas
  in
  assert (List.mem "view_image" names);
  let output =
    { Tool.stdout = ""; stderr = ""; exit_code = 0; truncated = false }
  in
  let call =
    { Model.id = "v"; name = "view_image";
      arguments = `Assoc ["path", `String "pixel.png"] }
  in
  assert (Agent_loop.tool_result_summary call output
          = Some "view_image path=\"pixel.png\" (ok)");
  match
    Tools.execute_with_models ~provider_model:"" ~models_path:"" ~session_dir:"/tmp"
      ~id:"x" ~call
  with
  | Error error -> assert (contains error "agent-loop interception")
  | Ok _ -> failwith "view_image reached ordinary dispatch"

let registry directory ~images =
  let path = Filename.concat directory "models.json" in
  let input = if images then "[\"text\",\"image\"]" else "[\"text\"]" in
  write path
    ("{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\","
     ^ "\"apiKey\":\"local\",\"models\":[{\"id\":\"model\",\"input\":"
     ^ input ^ "}]}}}");
  path

let fake_curl directory =
  let path = Filename.concat directory "fake-curl" in
  write path
    ("#!/bin/sh\nout=\nrequest=\ncount=0\n"
     ^ "if [ -f \"$CURL_COUNT\" ]; then count=$(cat \"$CURL_COUNT\"); fi\n"
     ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$CURL_COUNT\"\n"
     ^ "while [ $# -gt 0 ]; do\n"
     ^ "  case \"$1\" in\n"
     ^ "    --output) out=$2; shift 2 ;;\n"
     ^ "    --data-binary) request=$2; shift 2 ;;\n"
     ^ "    *) shift ;;\n"
     ^ "  esac\ndone\n"
     ^ "cp \"${request#@}\" \"$CURL_DIR/request-$count.json\"\n"
     ^ "printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"reply\"}}]}' > \"$out\"\n");
  Unix.chmod path 0o755;
  path

let read_all channel =
  let buffer = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  Buffer.contents buffer

let main_exe () =
  Unix.realpath (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")

let run_process ~arguments ~env ~input =
  let arguments = Array.append [| main_exe () |] arguments in
  let server_out, server_in, server_err =
    Unix.open_process_args_full (main_exe ()) arguments env
  in
  let commands =
    String.split_on_char '\n' input |> List.filter (fun line -> line <> "")
  in
  let is_prompt command =
    try
      match Boilerplate.Util.field "type" (Yojson.Basic.from_string command) with
      | Some (`String "prompt") -> true
      | _ -> false
    with Yojson.Json_error _ -> false
  in
  if not (List.exists is_prompt commands) then (
    output_string server_in input;
    close_out server_in;
    let output = read_all server_out in
    let errors = read_all server_err in
    let status = Unix.close_process_full (server_out, server_in, server_err) in
    output, errors, status)
  else (
    let captured = Buffer.create 4096 in
    let rec read_prompt_events () =
      let line = input_line server_out in
      Buffer.add_string captured line;
      Buffer.add_char captured '\n';
      let record = Yojson.Basic.from_string line in
      let finished =
        match Boilerplate.Util.field "type" record with
        | Some (`String "agent_settled") -> true
        | Some (`String "response") -> (
          match Boilerplate.Util.field "command" record,
                Boilerplate.Util.field "success" record with
          | Some (`String "prompt"), Some (`Bool false) -> true
          | _ -> false)
        | _ -> false
      in
      if not finished then read_prompt_events ()
    in
    List.iter
      (fun command ->
        output_string server_in command;
        output_char server_in '\n';
        flush server_in;
        if is_prompt command then read_prompt_events ())
      commands;
    close_out server_in;
    Buffer.add_string captured (read_all server_out);
    let output = Buffer.contents captured in
    let errors = read_all server_err in
    let status = Unix.close_process_full (server_out, server_in, server_err) in
    output, errors, status)

let environment values =
  let prefixes = List.map (fun (name, _) -> name ^ "=") values in
  Array.to_list (Unix.environment ())
  |> List.filter (fun entry -> not (List.exists (fun prefix -> String.starts_with ~prefix entry) prefixes))
  |> List.map (fun entry -> entry)
  |> List.append (List.map (fun (name, value) -> name ^ "=" ^ value) values)
  |> Array.of_list

let rpc_commands commands =
  String.concat "" (List.map (fun command -> Yojson.Basic.to_string command ^ "\n") commands)

let test_rpc_prompt_images_replay_and_redaction () =
  with_temp_dir (fun directory ->
      let config = registry directory ~images:true in
      let curl = fake_curl directory in
      let count = Filename.concat directory "count" in
      let _ = ok (Store.create ~session_dir:directory ~id:"rpc" ~cwd:directory) in
      let first =
        `Assoc ["id", `String "1"; "type", `String "prompt"; "message", `String "look";
                "images", `List [Image.to_json png_image]]
      in
      let second = `Assoc ["id", `String "2"; "type", `String "prompt"; "message", `String "again"] in
      let get = `Assoc ["id", `String "3"; "type", `String "get_messages"] in
      let output, errors, status =
        run_process
          ~arguments:[| "rpc"; "--session-dir"; directory; "--id"; "rpc";
                        "--provider-model"; "local/model"; "--models-path"; config |]
          ~env:(environment ["CURL", curl; "CURL_COUNT", count; "CURL_DIR", directory])
          ~input:(rpc_commands [first; second; get])
      in
      assert (status = Unix.WEXITED 0);
      assert (errors = "");
      assert (contains output "\"aborted\":false");
      assert (contains output "[image: image/png");
      assert (not (contains output png_image.Image.data));
      let first_request = read_file (Filename.concat directory "request-1.json") in
      let second_request = read_file (Filename.concat directory "request-2.json") in
      assert (contains first_request "\"type\":\"image_url\"");
      assert (contains second_request "\"type\":\"image_url\"");
      assert (contains second_request "data:image/png;base64,");
      let durable = read_file (Store.session_path directory "rpc") in
      assert (contains durable "\"type\":\"image\"");
      assert (contains durable png_image.Image.data))

let test_rpc_prompt_image_rejection () =
  with_temp_dir (fun directory ->
      let config = registry directory ~images:true in
      let curl = fake_curl directory in
      let count = Filename.concat directory "count" in
      let _ = ok (Store.create ~session_dir:directory ~id:"bad" ~cwd:directory) in
      let path = Store.session_path directory "bad" in
      let before = read_file path in
      let invalid =
        `Assoc ["id", `String "1"; "type", `String "prompt"; "message", `String "bad";
                "images", `List [`Assoc ["type", `String "image";
                                          "data", `String "!!!!";
                                          "mimeType", `String "image/png"]]]
      in
      let wrong_type =
        `Assoc ["id", `String "2"; "type", `String "prompt"; "message", `String "bad";
                "images", `String "not-an-array"]
      in
      let too_many =
        `Assoc ["id", `String "3"; "type", `String "prompt"; "message", `String "bad";
                "images",
                `List (List.init 5 (fun _ -> Image.to_json png_image))]
      in
      let output, errors, status =
        run_process
          ~arguments:[| "rpc"; "--session-dir"; directory; "--id"; "bad";
                        "--provider-model"; "local/model"; "--models-path"; config |]
          ~env:(environment ["CURL", curl; "CURL_COUNT", count; "CURL_DIR", directory])
          ~input:(rpc_commands [invalid; wrong_type; too_many])
      in
      assert (status = Unix.WEXITED 0);
      assert (errors = "");
      assert (contains output "\"success\":false");
      assert (contains output "invalid character");
      assert (contains output "prompt images must be an array");
      assert (contains output "exceeds 4 images");
      assert (not (contains output "\"disposition\":\"started\""));
      assert (not (contains output "agent_settled"));
      assert (read_file path = before);
      let text_config = registry directory ~images:false in
      let valid =
        `Assoc ["id", `String "4"; "type", `String "prompt"; "message", `String "bad";
                "images", `List [Image.to_json png_image]]
      in
      let output, errors, status =
        run_process
          ~arguments:[| "rpc"; "--session-dir"; directory; "--id"; "bad";
                        "--provider-model"; "local/model"; "--models-path"; text_config |]
          ~env:(environment ["CURL", curl; "CURL_COUNT", count; "CURL_DIR", directory])
          ~input:(rpc_commands [valid])
      in
      assert (status = Unix.WEXITED 0);
      assert (errors = "");
      assert (contains output "does not support image input");
      assert (not (contains output "\"disposition\":\"started\""));
      assert (read_file path = before))

let run_terminal directory ~config ~project ~input =
  let env =
    environment
      ["BOILERPLATE_CONFIG", "";
       "BOILERPLATE_PROJECT_DIR", project;
       "BOILERPLATE_PROJECT_READ_ONLY", "true";
       "CURL", fake_curl directory;
       "CURL_COUNT", Filename.concat directory "terminal-count";
       "CURL_DIR", directory]
  in
  run_process
    ~arguments:[| "--session-dir"; directory; "terminal"; "--id"; "terminal";
                  "--provider-model"; "local/model"; "--models-path"; config |]
    ~env ~input

let run_terminal_without_project directory ~config ~input =
  let env =
    environment
      ["BOILERPLATE_CONFIG", "";
       "BOILERPLATE_PROJECT_DIR", "";
       "BOILERPLATE_PROJECT_READ_ONLY", "";
       "CURL", fake_curl directory;
       "CURL_COUNT", Filename.concat directory "terminal-count";
       "CURL_DIR", directory]
  in
  run_process
    ~arguments:[| "--session-dir"; directory; "terminal"; "--id"; "terminal";
                  "--provider-model"; "local/model"; "--models-path"; config |]
    ~env ~input

let test_terminal_no_project_paths () =
  let inside =
    Filename.temp_file ~temp_dir:(Sys.getcwd ()) "boilerplate-terminal-image" ".png"
  in
  write inside png_raw;
  Fun.protect
    ~finally:(fun () -> try Sys.remove inside with Sys_error _ -> ())
    (fun () ->
      with_temp_dir (fun directory ->
          let config = registry directory ~images:true in
          let input =
            Printf.sprintf "/image %s\n/image\n/image /etc/passwd\n/image\n/image clear\n/quit\n"
              inside
          in
          let output, errors, status =
            run_terminal_without_project directory ~config ~input
          in
          assert (status = Unix.WEXITED 0);
          assert (contains output "Staged 1 image(s)");
          assert (contains errors "escapes its root");
          assert (contains output "Pending images cleared.")))

let test_terminal_image_staging () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      write (Filename.concat project "pixel.png") png_raw;
      let config = registry directory ~images:true in
      let input =
        "/image pixel.png\n/image\nhello\n/image\n/image clear\n/image\n/quit\n"
      in
      let output, errors, status = run_terminal directory ~config ~project ~input in
      assert (status = Unix.WEXITED 0);
      assert (errors = "");
      assert (contains output "Staged 1 image(s)");
      assert (contains output "[image: image/png");
      assert (contains output "Pending images cleared.");
      assert (contains output "No pending images.");
      let request = read_file (Filename.concat directory "request-1.json") in
      assert (contains request "\"type\":\"image_url\"");
      assert (contains request "data:image/png;base64,"));

  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      write (Filename.concat project "pixel.png") png_raw;
      let config = registry directory ~images:false in
      let input = "/image pixel.png\nhello\n/image\n/image clear\n/quit\n" in
      let output, errors, status = run_terminal directory ~config ~project ~input in
      assert (status = Unix.WEXITED 0);
      assert (contains errors "does not support image input");
      assert (contains output "pixel.png");
      assert (contains output "Pending images cleared.");
      let durable = read_file (Store.session_path directory "terminal") in
      assert (not (contains durable "\"type\":\"message\"")))

let test_terminal_image_errors () =
  with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let config = registry directory ~images:true in
      let input = "/image missing.png\n/image\n/image clear extra\n/quit\n" in
      let output, errors, status = run_terminal directory ~config ~project ~input in
      assert (status = Unix.WEXITED 0);
      assert (contains errors "missing.png");
      assert (contains errors "invalid arguments for /image");
      assert (contains output "No pending images."))

let () =
  Test_support.run_tests
    [test_view_image_success;
     test_view_image_failures;
     test_view_image_nested_session_guard;
     test_view_image_allowlist;
     test_compact_context_allowlist;
     test_text_only_history_rejected_before_compaction;
     test_view_image_schema_and_summary;
     test_rpc_prompt_images_replay_and_redaction;
     test_rpc_prompt_image_rejection;
     test_terminal_image_staging;
     test_terminal_image_errors;
     test_terminal_no_project_paths];
  print_endline "test_vision: ok"
