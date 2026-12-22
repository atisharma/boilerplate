let ( let* ) = Result.bind

module Store = Ocaml_agent.Store
module View = Ocaml_agent.View
module Runner = Ocaml_agent.Runner
module Tool = Ocaml_agent.Tool
module Inputs = Ocaml_agent.Inputs
module Web = Ocaml_agent.Web
module Fetch = Ocaml_agent.Fetch
module Search_store = Ocaml_agent.Search_store
module Rpc = Ocaml_agent.Rpc

exception Usage of string

let usage () =
  prerr_endline
    "usage: ocaml-agent [--session-dir DIR] <new|append|continue|run|run-tools|rpc|rpc-client|terminal|shell|web-search|fetch-content|get-search-results|get-search-content|skills-list|skill|memory|show|page|search|fork|rollback|context-edit|branch-summary|custom-message|compact|compact-auto|import-pi|list> ..."

let rec parse_global directory = function
  | [] -> (directory, [])
  | "--session-dir" :: directory :: rest -> parse_global directory rest
  | "--session-dir" :: [] -> raise (Usage "--session-dir requires a directory")
  | first :: rest ->
    let directory, arguments = parse_global directory rest in
    (directory, first :: arguments)

let join_words words = String.concat " " words

let read_json_file path =
  try
    let channel = open_in_bin path in
    let text =
      Fun.protect
        ~finally:(fun () -> close_in channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Ok (Yojson.Basic.from_string ~fname:path text)
  with
  | Sys_error message -> Error message
  | End_of_file -> Error (Printf.sprintf "%s: unexpected end of file" path)
  | Yojson.Json_error message -> Error (Printf.sprintf "%s: %s" path message)

let terminal_field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let terminal_string_field name json =
  match terminal_field name json with
  | Some (`String value) -> Some value
  | _ -> None

let terminal_error_text record =
  match terminal_string_field "error" record with
  | Some error -> error
  | None -> "RPC command failed"

let terminal_print_error message =
  prerr_endline message;
  flush stderr

let terminal_print_json json =
  print_endline (Yojson.Basic.to_string json);
  flush stdout

let terminal_print_data_response record =
  match terminal_field "success" record with
  | Some (`Bool false) -> terminal_print_error (terminal_error_text record)
  | Some (`Bool true) -> (
    match terminal_field "data" record with
    | Some data -> terminal_print_json data
    | None -> terminal_print_error "RPC response has no data")
  | _ -> terminal_print_error "RPC response has no success status"

let terminal_print_entry_response record =
  match terminal_field "success" record with
  | Some (`Bool false) -> terminal_print_error (terminal_error_text record)
  | Some (`Bool true) -> (
    match terminal_field "data" record with
    | Some (`Assoc fields) -> (
      match List.assoc_opt "entryId" fields with
      | Some (`String entry_id) ->
        print_endline entry_id;
        flush stdout
      | _ -> terminal_print_error "RPC response has no entryId")
    | _ -> terminal_print_error "RPC response has no entryId")
  | _ -> terminal_print_error "RPC response has no success status"

let rec terminal_read_response connection =
  match Rpc.read_line connection with
  | Error error -> Error error
  | Ok None -> Error "RPC server closed the connection"
  | Ok (Some line) ->
    (match Yojson.Basic.from_string line with
     | exception Yojson.Json_error message ->
       Error ("invalid RPC response: " ^ message)
     | record -> (
       match terminal_field "type" record with
       | Some (`String "response") -> Ok record
       | _ -> terminal_read_response connection))

let terminal_request connection ~entry_id request =
  match Rpc.send_request connection request with
  | Error error -> Error error
  | Ok () -> (
    match terminal_read_response connection with
    | Error error -> Error error
    | Ok response ->
      if entry_id then terminal_print_entry_response response
      else terminal_print_data_response response;
      Ok ())

let terminal_texts content =
  match content with
  | `String text -> [text]
  | `List blocks ->
    List.filter_map
      (fun block ->
        match block with
        | `Assoc fields -> (
          match List.assoc_opt "type" fields, List.assoc_opt "text" fields with
          | Some (`String "text"), Some (`String text) -> Some text
          | _ -> None)
        | _ -> None)
      blocks
  | _ -> []

let terminal_message_texts record =
  match terminal_field "message" record with
  | Some message -> (match terminal_field "content" message with
                     | Some content -> terminal_texts content
                     | None -> [])
  | None -> []

let terminal_print_deltas record final_delta =
  List.iter
    (fun text ->
      if text <> "" then (
        print_string text;
        flush stdout;
        final_delta := true))
    (terminal_message_texts record)

let terminal_print_final_text record final_delta =
  if not !final_delta then
    let texts = terminal_message_texts record in
    if texts <> [] then (
      List.iter print_string texts;
      print_newline ();
      flush stdout)

let terminal_print_tool_result record final_delta =
  final_delta := false;
  (match terminal_string_field "toolName" record with
   | Some tool_name -> print_endline ("tool_result: " ^ tool_name)
   | None -> print_endline "tool_result");
  flush stdout

let rec terminal_read_prompt connection final_delta =
  match Rpc.read_line connection with
  | Error error -> Error error
  | Ok None -> Error "RPC server closed the connection"
  | Ok (Some line) ->
    (match Yojson.Basic.from_string line with
     | exception Yojson.Json_error message ->
       Error ("invalid RPC response: " ^ message)
     | record -> terminal_handle_prompt_record connection final_delta record)

and terminal_handle_prompt_record connection final_delta record =
  match terminal_field "type" record with
  | Some (`String "response") -> (
    match terminal_field "success" record with
    | Some (`Bool false) ->
      terminal_print_error (terminal_error_text record);
      Ok ()
    | _ -> terminal_read_prompt connection final_delta)
  | Some (`String "message_update") ->
    terminal_print_deltas record final_delta;
    terminal_read_prompt connection final_delta
  | Some (`String "tool_result") ->
    terminal_print_tool_result record final_delta;
    terminal_read_prompt connection final_delta
  | Some (`String "message_end") ->
    terminal_print_final_text record final_delta;
    terminal_read_prompt connection final_delta
  | Some (`String "agent_settled") ->
    if terminal_field "aborted" record = Some (`Bool true) then
      terminal_print_error (terminal_error_text record)
    else ();
    Ok ()
  | _ -> terminal_read_prompt connection final_delta

let rec terminal_skip_separators line index =
  if index < String.length line then
    match line.[index] with
    | ' ' | '\t' | '\r' -> terminal_skip_separators line (index + 1)
    | _ -> index
  else index

let rec terminal_word_end line index =
  if index < String.length line then
    match line.[index] with
    | ' ' | '\t' | '\r' -> index
    | _ -> terminal_word_end line (index + 1)
  else index

let terminal_words line =
  let rec collect index acc =
    let index = terminal_skip_separators line index in
    if index = String.length line then List.rev acc
    else
      let ending = terminal_word_end line index in
      collect ending (String.sub line index (ending - index) :: acc)
  in
  collect 0 []

let terminal_read_replacement path =
  match read_json_file path with
  | Error error -> Error error
  | Ok (`Null as replacement) -> Ok replacement
  | Ok (`Assoc fields as replacement) ->
    if List.exists (fun (name, _) -> name = "content") fields then Ok replacement
    else Error "context_edit replacement has no content"
  | Ok _ -> Error "context_edit replacement must be an object or null"

let terminal_help () =
  print_endline "/state - show session state";
  print_endline "/messages - show session messages";
  print_endline "/rollback ENTRY_ID - roll back to an entry";
  print_endline "/context-edit TARGET FILE - replace message content";
  print_endline "/context-edit --delete TARGET - delete message content";
  print_endline "/help - show this help";
  print_endline "/quit - exit the terminal";
  flush stdout

type terminal_slash_result =
  | Terminal_continue
  | Terminal_quit
  | Terminal_error of string

let terminal_continue_request connection ~entry_id request =
  match terminal_request connection ~entry_id request with
  | Ok () -> Terminal_continue
  | Error error -> Terminal_error error

let terminal_handle_slash connection line =
  match terminal_words line with
  | ["/quit"] -> Terminal_quit
  | ["/help"] ->
    terminal_help ();
    Terminal_continue
  | ["/state"] ->
    terminal_continue_request connection ~entry_id:false
      (`Assoc ["type", `String "get_state"])
  | ["/messages"] ->
    terminal_continue_request connection ~entry_id:false
      (`Assoc ["type", `String "get_messages"])
  | ["/rollback"; target_id] when target_id <> "" ->
    terminal_continue_request connection ~entry_id:true
      (`Assoc ["type", `String "rollback"; "targetId", `String target_id])
  | ["/context-edit"; "--delete"; target_id] when target_id <> "" ->
    terminal_continue_request connection ~entry_id:true
      (`Assoc ["type", `String "context_edit"; "targetId", `String target_id;
               "replacement", `Null])
  | ["/context-edit"; target_id; file] when target_id <> "" && target_id <> "--delete" -> (
    match terminal_read_replacement file with
    | Error error ->
      terminal_print_error error;
      Terminal_continue
    | Ok replacement ->
      terminal_continue_request connection ~entry_id:true
        (`Assoc ["type", `String "context_edit"; "targetId", `String target_id;
                 "replacement", replacement]))
  | command :: _
    when List.mem command
           ["/quit"; "/help"; "/state"; "/messages"; "/rollback";
            "/context-edit"] ->
    terminal_print_error ("invalid arguments for " ^ command);
    Terminal_continue
  | command :: _ ->
    terminal_print_error ("unknown terminal command: " ^ command);
    Terminal_continue
  | [] -> Terminal_continue

let run_terminal ~session_dir ~id ~provider_model ~models_path =
  match Rpc.open_connection ~session_dir ~id ~provider_model ~models_path with
  | Error error -> Error error
  | Ok connection ->
    let next_prompt = ref 0 in
    let rec loop () =
      let input =
        try Some (input_line stdin) with End_of_file -> None
      in
      match input with
      | None -> Rpc.close_connection connection
      | Some line when String.trim line = "" -> loop ()
      | Some line when line.[0] = '/' -> (
        match terminal_handle_slash connection line with
        | Terminal_quit -> Rpc.close_connection connection
        | Terminal_continue -> loop ()
        | Terminal_error error -> Error error)
      | Some line ->
        incr next_prompt;
        let request_id = Printf.sprintf "terminal-%d" !next_prompt in
        let final_delta = ref false in
        let request =
          `Assoc ["id", `String request_id; "type", `String "prompt";
                  "message", `String line]
        in
        (match Rpc.send_request connection request with
         | Error error -> Error error
         | Ok () -> (
           match terminal_read_prompt connection final_delta with
           | Ok () -> loop ()
           | Error error -> Error error))
    in
    Fun.protect
      ~finally:(fun () -> ignore (Rpc.close_connection connection))
      (fun () -> loop ())

let parse_nonnegative value =
  match int_of_string_opt value with
  | Some number when number >= 0 -> Ok number
  | _ -> Error "expected a non-negative integer"

let parse_content_args = function
  | [] -> Ok (0, None, None, "case-insensitive")
  | [offset] -> (
    match parse_nonnegative offset with
    | Error error -> Error error
    | Ok offset -> Ok (offset, None, None, "case-insensitive"))
  | [offset; limit] -> (
    match parse_nonnegative offset, parse_nonnegative limit with
    | Error error, _ | _, Error error -> Error error
    | Ok offset, Ok limit -> Ok (offset, Some limit, None, "case-insensitive"))
  | [offset; limit; find_text] -> (
    match parse_nonnegative offset, parse_nonnegative limit with
    | Error error, _ | _, Error error -> Error error
    | Ok offset, Ok limit -> Ok (offset, Some limit, Some find_text, "case-insensitive"))
  | [offset; limit; find_text; find_mode] -> (
    match parse_nonnegative offset, parse_nonnegative limit with
    | Error error, _ | _, Error error -> Error error
    | Ok offset, Ok limit -> Ok (offset, Some limit, Some find_text, find_mode))
  | _ -> Error "get-search-content accepts ID, offset, limit, find text, and optional find mode"

let keep_argument = function
  | [] -> 1
  | [value] -> (
    match int_of_string_opt value with
    | Some keep when keep >= 0 -> keep
    | _ -> raise (Usage "keep must be a non-negative integer"))
  | _ -> raise (Usage "compact-auto accepts at most one keep count")

let page_markdown markdown =
  let path = Filename.temp_file "ocaml-agent-view" ".md" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin path in
      output_string channel markdown;
      close_out channel;
      let pager =
        match Sys.getenv_opt "PAGER" with Some pager -> pager | None -> "less"
      in
      let pager_words =
        String.split_on_char ' ' pager |> List.filter (fun word -> word <> "")
      in
      if pager_words = [] then Error "PAGER is empty"
      else
        let* status = Ocaml_agent.Process.run (pager_words @ [path]) in
        if status = 0 then Ok ()
        else Error (Printf.sprintf "pager exited with status %d" status))

let search_sessions session_dir pattern =
  match
    Ocaml_agent.Process.run ["rg"; "--fixed-strings"; "--glob"; "*.jsonl"; "--"; pattern; session_dir]
  with
  | Ok (0 | 1) -> Ok ()
  | Ok status -> Error (Printf.sprintf "rg exited with status %d" status)
  | Error error -> Error error

let list_sessions session_dir =
  try
    let entries = Sys.readdir session_dir in
    Array.iter
      (fun name ->
        if Filename.check_suffix name ".jsonl" then
          print_endline (Filename.remove_extension name))
      entries;
    Ok ()
  with Sys_error message -> Error message

let parse_rpc_options arguments =
  let default_models_path =
    match Sys.getenv_opt "OCAML_AGENT_MODELS" with
    | Some path -> path
    | None -> "/pi/shared/models.json"
  in
  let rec loop id provider_model models_path = function
    | [] -> Ok (id, provider_model, models_path)
    | "--id" :: value :: rest -> loop value provider_model models_path rest
    | "--provider-model" :: value :: rest -> loop id value models_path rest
    | "--models-path" :: value :: rest -> loop id provider_model value rest
    | _ -> Error "invalid RPC options"
  in
  loop "default" "ninfer-jupiter/nemochonk-nano" default_models_path arguments

let split_rpc_options arguments =
  let rec loop acc = function
    | [] -> (List.rev acc, [])
    | ((("--id" | "--provider-model" | "--models-path") as option) :: value :: rest) ->
      let options, prompt = loop (value :: option :: acc) rest in
      (options, prompt)
    | (("--id" | "--provider-model" | "--models-path") as option) :: rest ->
      loop (option :: acc) rest
    | first :: rest -> (List.rev acc, first :: rest)
  in
  loop [] arguments

let execute session_dir = function
  | "rpc-client" :: arguments -> (
    let option_arguments, prompt_words = split_rpc_options arguments in
    match parse_rpc_options option_arguments with
    | Error error -> Error error
    | Ok (id, provider_model, models_path) -> (
      if prompt_words = [] then Error "rpc-client requires a prompt"
      else
        let* _ =
          Rpc.client_with_callback ~on_line:(fun line ->
              print_endline line;
              flush stdout)
            ~session_dir ~id ~provider_model ~models_path
            ~prompt:(join_words prompt_words)
        in
        Ok ()))

  | "rpc" :: arguments -> (
    match parse_rpc_options arguments with
    | Error error -> Error error
    | Ok (id, provider_model, models_path) ->
      Rpc.serve ~session_dir ~id ~provider_model ~models_path)

  | "terminal" :: arguments -> (
    match parse_rpc_options arguments with
    | Error error -> Error error
    | Ok (id, provider_model, models_path) ->
      run_terminal ~session_dir ~id ~provider_model ~models_path)

  | ["new"; id] ->
    let* path = Store.create ~session_dir ~id ~cwd:(Sys.getcwd ()) in
    print_endline path;
    Ok ()
  | "append" :: id :: role :: words when words <> [] ->
    let* _entry_id = Store.append_message ~session_dir ~id ~role ~text:(join_words words) in
    Ok ()
  | "continue" :: id :: words when words <> [] ->
    let* _ =
      Store.append_message ~session_dir ~id ~role:"user" ~text:(join_words words)
    in
    Ok ()
  | "run-tools" :: "--stream" :: id :: provider_model :: words when words <> [] ->
    let models_path =
      match Sys.getenv_opt "OCAML_AGENT_MODELS" with
      | Some path -> path
      | None -> "/pi/shared/models.json"
    in
    let* run =
      Runner.run_tools_with_callback
        ~on_text_delta:(fun delta ->
          print_string delta;
          flush stdout)
        ~on_tool_result:(fun _ -> ())
        ~session_dir ~id ~provider_model ~models_path
        ~prompt:(join_words words)
    in
    (match run.Runner.error with
     | Some error -> Error error
     | None -> (
       match run.Runner.reply with
       | Some _ -> Ok ()
       | None -> Error "tool run ended without a reply"))
  | "run-tools" :: "--stream" :: _ ->
    Error "run-tools --stream requires id, provider model, and prompt"
  | "run-tools" :: id :: provider_model :: words when words <> [] ->
    let models_path =
      match Sys.getenv_opt "OCAML_AGENT_MODELS" with
      | Some path -> path
      | None -> "/pi/shared/models.json"
    in
    let* reply =
      Runner.run_tools ~session_dir ~id ~provider_model ~models_path
        ~prompt:(join_words words)
    in
    print_endline reply;
    Ok ()
  | "run" :: id :: provider_model :: words when words <> [] ->
    let models_path =
      match Sys.getenv_opt "OCAML_AGENT_MODELS" with
      | Some path -> path
      | None -> "/pi/shared/models.json"
    in
    let* reply =
      Runner.run ~session_dir ~id ~provider_model ~models_path ~prompt:(join_words words)
    in
    print_endline reply;
    Ok ()
  | "shell" :: id :: words when words <> [] ->
    let* result =
      Tool.execute ~session_dir ~id ~argv:["/bin/sh"; "-c"; join_words words]
    in
    print_string result.Tool.stdout;
    prerr_string result.Tool.stderr;
    if result.Tool.exit_code = 0 then Ok ()
    else exit result.Tool.exit_code
  | ["get-search-results"; id] ->
    let* text = Search_store.load_search ~id in
    print_string text;
    Ok ()
  | "get-search-content" :: id :: arguments -> (
    match parse_content_args arguments with
    | Error error -> Error error
    | Ok (offset, limit, find_text, find_mode) -> (
      let* case_insensitive = Search_store.case_insensitive_of_mode (Some find_mode) in
      let* text = Search_store.load_fetch ~id in
      let output =
        match find_text with
        | Some needle ->
          Search_store.find ~text ~needle ~case_insensitive ~offset ~limit
        | None -> Search_store.slice ~text ~offset ~limit
      in
      print_string output;
      Ok ()))
  | ["fetch-content"; url] ->
    let* output = Fetch.execute ~url in
    print_string output.Tool.stdout;
    prerr_string output.Tool.stderr;
    if output.Tool.exit_code = 0 then Ok ()
    else exit output.Tool.exit_code
  | "web-search" :: words when words <> [] ->
    let* output = Web.execute ~query:(join_words words) in
    print_string output.Tool.stdout;
    prerr_string output.Tool.stderr;
    if output.Tool.exit_code = 0 then Ok ()
    else exit output.Tool.exit_code
  | ["skills-list"] ->
    let root =
      match Sys.getenv_opt "OCAML_AGENT_SKILLS" with
      | Some root -> root
      | None -> "./skills"
    in
    let* names = Inputs.list_skills ~root in
    List.iter print_endline names;
    Ok ()
  | ["skill"; name] ->
    let root =
      match Sys.getenv_opt "OCAML_AGENT_SKILLS" with
      | Some root -> root
      | None -> "./skills"
    in
    let* text = Inputs.read_skill ~root ~name in
    print_string text;
    Ok ()
  | ["memory"; relative_path] ->
    let root =
      match Sys.getenv_opt "OCAML_AGENT_MEMORY" with
      | Some root -> root
      | None -> "./memory"
    in
    let* text = Inputs.read_memory ~root ~relative_path in
    print_string text;
    Ok ()
  | ["show"; "--context"; id] ->
    let* session = Store.read ~session_dir ~id in
    let* markdown = View.render_context session in
    print_string markdown;
    Ok ()
  | ["show"; id] ->
    let* session = Store.read ~session_dir ~id in
    let* markdown = View.render_markdown session in
    print_string markdown;
    Ok ()
  | ["page"; id] ->
    let* session = Store.read ~session_dir ~id in
    let* markdown = View.render_markdown session in
    page_markdown markdown
  | "search" :: words when words <> [] -> search_sessions session_dir (join_words words)
  | ["fork"; source_id; entry_id; new_id] ->
    let* path = Store.fork ~session_dir ~source_id ~entry_id ~new_id in
    print_endline path;
    Ok ()
  | ["rollback"; id; target_id] ->
    let* _ = Store.rollback ~session_dir ~id ~target_id in
    Ok ()
  | ["context-edit"; id; target_id; "--delete"] ->
    let* entry_id =
      Store.append_context_edit ~session_dir ~id ~target_id ~replacement:`Null
    in
    print_endline entry_id;
    Ok ()
  | ["context-edit"; id; target_id; file] ->
    let* replacement = read_json_file file in
    let* entry_id =
      Store.append_context_edit ~session_dir ~id ~target_id ~replacement
    in
    print_endline entry_id;
    Ok ()
  | "branch-summary" :: id :: words when words <> [] ->
    let* entry_id =
      Store.append_branch_summary ~session_dir ~id ~summary:(join_words words)
    in
    print_endline entry_id;
    Ok ()
  | ["branch-summary"; _] -> Error "branch summary is empty"
  | ["custom-message"; id; file] ->
    let* content = read_json_file file in
    let* entry_id = Store.append_custom_message ~session_dir ~id ~content in
    print_endline entry_id;
    Ok ()
  | "compact-auto" :: id :: arguments ->
    let keep_user_turns = keep_argument arguments in
    let* _ = Store.compact_auto ~session_dir ~id ~keep_user_turns in
    Ok ()
  | "compact" :: id :: first_kept_entry_id :: words when words <> [] ->
    let* _ =
      Store.compact ~session_dir ~id ~first_kept_entry_id ~summary:(join_words words)
    in
    Ok ()
  | ["import-pi"; source_path; new_id] ->
    let* path = Store.import_pi ~session_dir ~source_path ~new_id in
    print_endline path;
    Ok ()
  | ["list"] -> list_sessions session_dir
  | _ -> raise (Usage "invalid command or arguments")

let () =
  try
    let arguments = List.tl (Array.to_list Sys.argv) in
    let session_dir, command = parse_global "./sessions" arguments in
    (match execute session_dir command with
     | Ok () -> ()
     | Error error ->
       prerr_endline error;
       exit 1)
  with
  | Usage message ->
    prerr_endline message;
    usage ();
    exit 2
  | Sys_error message ->
    prerr_endline message;
    exit 1
