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
    "usage: ocaml-agent [--session-dir DIR] <new|append|continue|run|run-tools|rpc|rpc-client|shell|web-search|fetch-content|get-search-results|get-search-content|skills-list|skill|memory|show|page|search|fork|rollback|context-edit|branch-summary|custom-message|compact|compact-auto|import-pi|list> ..."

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
