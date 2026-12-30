let ( let* ) = Result.bind

module Store = Boilerplate.Store
module Session = Boilerplate.Session
module Tui_sessions = Boilerplate.Tui_sessions
module View = Boilerplate.View
module Runner = Boilerplate.Runner
module Tool = Boilerplate.Tool
module Inputs = Boilerplate.Inputs
module Memory_runtime = Boilerplate.Memory_runtime
module Web = Boilerplate.Web
module Fetch = Boilerplate.Fetch
module Search_store = Boilerplate.Search_store
module Session_index = Boilerplate.Session_index
module State_report = Boilerplate.State_report
module Rpc = Boilerplate.Rpc
module Config = Boilerplate.Config
module Network_policy = Boilerplate.Network_policy
module Project = Boilerplate.Project
module Model = Boilerplate.Model
module Model_profile = Boilerplate.Model_profile
module Terminal_style = Boilerplate.Terminal_style
module Terminal_title = Boilerplate.Terminal_title
module Image = Boilerplate.Image
module Tui = Boilerplate.Tui
module Util = Boilerplate.Util
module Version = Boilerplate.Version

exception Usage of string
exception Help
exception Show_version

type project_selection = {
  directory : string;
  read_only : bool;
}

let usage_text =
  String.concat "\n"
    [ "usage: boilerplate [GLOBAL OPTIONS] COMMAND [OPTIONS] [ARGUMENTS]";
      "";
      "Global options:";
      "  --config FILE                 select a TOML configuration file";
      "  --session-dir DIR             select the session directory";
      "  --project DIR                 attach a read-write project";
      "  --project-read-only DIR       attach a read-only project";
      "  --network MODE                set sandbox network policy";
      "  --secrets-mount DIR           add a read-only secrets mount (repeatable)";
      "  --help, -h                  show top-level help (pre-command only)";
      "  --version                   print the version (pre-command only)";
      "";
      "RPC and model options:";
      "  --id ID                       select the session id (default: derived from the working directory)";
      "  --provider-model PROVIDER/MODEL";
      "  --models-path FILE            select the model registry";
      "  --profile NAME                select a named profile";
      "  --thinking LEVEL              off|minimal|low|medium|high|xhigh|max";
      "  --show-thinking / --hide-thinking";
      "";
      "Commands include new, append, continue, run, run-tools, rpc, rpc-client,";
      "terminal, tui, shell, web-search, fetch-content, get-search-results,";
      "get-search-content, skills-list, skill, memory, show, page, search, fork,";
      "rollback, context-edit, branch-summary, custom-message, compact,";
      "compact-auto, import-pi, list, and session-index rebuild.";
      "";
      "Per-command help is not provided; see docs/cli.md for command documentation.";
      "See docs/cli.md for the complete command and option reference." ]

let print_usage channel =
  output_string channel usage_text;
  output_char channel '\n';
  flush channel

let usage () = print_usage stderr
let help () = print_usage stdout

let select_project project directory read_only =
  match project with
  | Some selection when selection.read_only <> read_only ->
    raise (Usage "--project and --project-read-only are mutually exclusive")
  | Some _ -> raise (Usage "duplicate project option")
  | _ ->
    if String.trim directory = "" then
      raise (Usage "project directory must not be empty");
    { directory; read_only }

let set_once option current value =
  match current with
  | Some _ -> raise (Usage ("duplicate " ^ option ^ " option"))
  | None -> Some value

type global_scan = Scan_all | Scan_until of int

let global_scan command =
  match command with
  | "rpc-client" | "web-search" | "search" -> Scan_until 0
  | "run" | "run-tools" | "continue" | "shell" | "branch-summary"
  | "get-search-content" -> Scan_until 1
  | "append" | "compact" -> Scan_until 2
  | _ -> Scan_all

let options_with_value command =
  match command with
  | "rpc-client" | "rpc" | "terminal" | "tui" ->
    [ "--id"; "--provider-model"; "--models-path"; "--profile"; "--thinking" ]
  | "run" | "run-tools" ->
    [ "--provider-model"; "--models-path"; "--profile"; "--thinking" ]
  | _ -> []

let flags_without_value command =
  match command with
  | "run-tools" -> [ "--stream" ]
  | "terminal" | "tui" -> [ "--show-thinking"; "--hide-thinking" ]
  | "show" -> [ "--context" ]
  | "context-edit" -> [ "--delete" ]
  | _ -> []

type global_selection = {
  config_path : string option;
  session_dir : string option;
  project : project_selection option;
  network : string option;
  secrets_mounts : string list option;
}

let empty_global_selection =
  { config_path = None; session_dir = None; project = None; network = None;
    secrets_mounts = None }

let select_network selection mode =
  let mode =
    match set_once "--network" selection.network mode with
    | Some mode -> mode
    | None -> assert false
  in
  match Network_policy.parse mode with
  | Error error -> raise (Usage error)
  | Ok policy -> { selection with network = Some (Network_policy.to_string policy) }

let add_secrets_mount selection directory =
  if String.trim directory = "" then
    raise (Usage "--secrets-mount requires a non-empty directory");
  let mounts =
    match selection.secrets_mounts with
    | None -> []
    | Some mounts -> mounts
  in
  { selection with secrets_mounts = Some (mounts @ [directory]) }

let apply_cli_environment selection =
  (match selection.network with
   | Some mode -> Unix.putenv "BOILERPLATE_SANDBOX_NETWORK" mode
   | None -> ());
  match selection.secrets_mounts with
  | None -> ()
  | Some mounts ->
    let json =
      Yojson.Basic.to_string (`List (List.map (fun path -> `String path) mounts))
    in
    Unix.putenv "BOILERPLATE_SANDBOX_SECRETS_MOUNTS" json

let rec parse_global selection = function
  | [] -> (selection, [])
  | "--config" :: path :: rest ->
    parse_global
      { selection with config_path = set_once "--config" selection.config_path path }
      rest
  | "--config" :: [] -> raise (Usage "--config requires a file")
  | "--session-dir" :: new_directory :: rest ->
    parse_global
      { selection with
        session_dir = set_once "--session-dir" selection.session_dir new_directory }
      rest
  | "--session-dir" :: [] -> raise (Usage "--session-dir requires a directory")
  | "--project" :: project_directory :: rest ->
    let project = Some (select_project selection.project project_directory false) in
    parse_global { selection with project } rest
  | "--project" :: [] -> raise (Usage "--project requires a directory")
  | "--project-read-only" :: project_directory :: rest ->
    let project = Some (select_project selection.project project_directory true) in
    parse_global { selection with project } rest
  | "--project-read-only" :: [] ->
    raise (Usage "--project-read-only requires a directory")
  | "--network" :: mode :: rest -> parse_global (select_network selection mode) rest
  | "--network" :: [] -> raise (Usage "--network requires a mode")
  | "--secrets-mount" :: directory :: rest ->
    parse_global (add_secrets_mount selection directory) rest
  | "--secrets-mount" :: [] ->
    raise (Usage "--secrets-mount requires a directory")
  | ("--help" | "-h") :: [] -> raise Help
  | "--version" :: [] -> raise Show_version
  | first :: rest ->
    let selection, arguments = parse_command_globals first selection rest in
    (selection, first :: arguments)
and parse_command_globals command selection arguments =
  let scan = global_scan command in
  let option_with_value = options_with_value command in
  let option_without_value = flags_without_value command in
  let extract_globals =
    match scan with Scan_all -> true | Scan_until limit -> limit > 0
  in
  let rec loop selection positional acc = function
    | [] -> (selection, List.rev acc)
    | remaining ->
      let stopped =
        match scan with
        | Scan_all -> false
        | Scan_until limit -> limit > 0 && positional >= limit
      in
      if stopped then (selection, List.rev acc @ remaining)
      else
        match remaining with
        | [] -> (selection, List.rev acc)
        | "--config" :: path :: rest when extract_globals ->
          loop
            { selection with
              config_path = set_once "--config" selection.config_path path }
            positional acc rest
        | "--config" :: [] when extract_globals ->
          raise (Usage "--config requires a file")
        | "--session-dir" :: new_directory :: rest when extract_globals ->
          loop
            { selection with
              session_dir =
                set_once "--session-dir" selection.session_dir new_directory }
            positional acc rest
        | "--session-dir" :: [] when extract_globals ->
          raise (Usage "--session-dir requires a directory")
        | "--project" :: project_directory :: rest when extract_globals ->
          let project = Some (select_project selection.project project_directory false) in
          loop { selection with project } positional acc rest
        | "--project" :: [] when extract_globals ->
          raise (Usage "--project requires a directory")
        | "--project-read-only" :: project_directory :: rest when extract_globals ->
          let project = Some (select_project selection.project project_directory true) in
          loop { selection with project } positional acc rest
        | "--project-read-only" :: [] when extract_globals ->
          raise (Usage "--project-read-only requires a directory")
        | "--network" :: mode :: rest when extract_globals ->
          loop (select_network selection mode) positional acc rest
        | "--network" :: [] when extract_globals ->
          raise (Usage "--network requires a mode")
        | "--secrets-mount" :: directory :: rest when extract_globals ->
          loop (add_secrets_mount selection directory) positional acc rest
        | "--secrets-mount" :: [] when extract_globals ->
          raise (Usage "--secrets-mount requires a directory")
        | option :: value :: rest when List.mem option option_with_value ->
          loop selection positional (value :: option :: acc) rest
        | option :: rest when List.mem option option_without_value ->
          loop selection positional (option :: acc) rest
        | first :: rest -> (
          match scan with
          | Scan_all -> loop selection positional (first :: acc) rest
          | Scan_until 0 -> (selection, List.rev acc @ (first :: rest))
          | Scan_until _ ->
            loop selection (positional + 1) (first :: acc) rest)
  in
  loop selection 0 [] arguments

let configured_models_path () =
  match Sys.getenv_opt "BOILERPLATE_MODELS" with
  | Some path when path <> "" -> Ok path
  | _ -> Error "no model registry configured: set [models] registry or BOILERPLATE_MODELS"

let join_words words = String.concat " " words

let require_non_empty label value =
  if String.trim value = "" then Error (label ^ " must not be empty") else Ok ()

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

let terminal_theme = ref Terminal_style.default_theme

let terminal_ansi_code code =
  match !terminal_theme, code with
  | Terminal_style.Dark, _ -> code
  | Light, "2" -> "1"
  | Light, "2;35" -> "35"
  | Light, "1;36" -> "1;34"
  | Light, "1;32" -> "1;34"
  | Light, "36" -> "34"
  | Light, _ -> code

let terminal_ansi code text =
  "\027[" ^ terminal_ansi_code code ^ "m" ^ text ^ "\027[0m"

let terminal_prompt_ansi continuing text =
  let code =
    match !terminal_theme, continuing with
    | Terminal_style.Dark, true -> "2"
    | Dark, false -> "1;32"
    | Light, true -> "34"
    | Light, false -> "1;34"
  in
  terminal_ansi code text

let parse_terminal_color_mode value =
  match String.lowercase_ascii (String.trim value) with
  | "" | "auto" -> Ok Terminal_style.Auto
  | "always" | "true" | "on" | "yes" -> Ok Terminal_style.Always
  | "never" | "false" | "off" | "no" -> Ok Terminal_style.Never
  | _ ->
    Error
      "BOILERPLATE_COLOR must be auto, always, or never; aliases: true/on/yes, false/off/no"

let configured_terminal_color_mode () =
  match Sys.getenv_opt "BOILERPLATE_COLOR" with
  | None | Some "" -> Ok Terminal_style.Auto
  | Some value -> parse_terminal_color_mode value

let terminal_show_thinking = ref false

let parse_terminal_show_thinking value =
  match String.lowercase_ascii (String.trim value) with
  | "true" | "1" | "on" | "yes" -> Ok true
  | "false" | "0" | "off" | "no" -> Ok false
  | _ ->
    Error
      "BOILERPLATE_SHOW_THINKING must be true/1/on/yes or false/0/off/no"

let configured_terminal_show_thinking () =
  match Sys.getenv_opt "BOILERPLATE_SHOW_THINKING" with
  | None | Some "" -> Ok false
  | Some value -> parse_terminal_show_thinking value

let terminal_mode_enables_color mode =
  let stdout_is_tty = try Unix.isatty Unix.stdout with _ -> false in
  Terminal_style.color_enabled ~mode ~stdout_isatty:stdout_is_tty
    ~term:(Sys.getenv_opt "TERM") ~no_color:(Sys.getenv_opt "NO_COLOR")

let terminal_styling = ref false

let terminal_input_prompt () =
  match Sys.getenv_opt "BOILERPLATE_INPUT_PROMPT" with
  | Some value when value <> "" -> value
  | None | Some _ -> "> "

let terminal_agent_prefix () =
  match Sys.getenv_opt "BOILERPLATE_AGENT_PREFIX" with
  | Some value -> value
  | None -> ""

let terminal_print_error message =
  if !terminal_styling then prerr_endline (terminal_ansi "31" message)
  else prerr_endline message;
  flush stderr

let terminal_sanitize_notice text =
  let buffer = Buffer.create (String.length text) in
  String.iter
    (fun character ->
      match character with
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | character ->
        let code = Char.code character in
        if code < 32 || code = 127 then
          Buffer.add_string buffer (Printf.sprintf "\\x%02X" code)
        else Buffer.add_char buffer character)
    text;
  Buffer.contents buffer

let terminal_ends_with suffix text =
  let suffix_length = String.length suffix in
  let text_length = String.length text in
  text_length >= suffix_length
  && String.sub text (text_length - suffix_length) suffix_length = suffix

let terminal_style_status text =
  let length = String.length text in
  if terminal_ends_with "(ok)" text then
    let start = length - String.length "(ok)" in
    String.sub text 0 start ^ terminal_ansi "32" "(ok)"
  else if length > 0 && text.[length - 1] = ')' then
    let rec find_exit index =
      if index < 0 then None
      else if index + 7 <= length
              && String.sub text index 7 = " (exit "
      then Some index
      else find_exit (index - 1)
    in
    match find_exit (length - 7) with
    | Some index ->
      let start = index + 1 in
      String.sub text 0 start
      ^ terminal_ansi "31" (String.sub text start (length - start))
    | None -> text
  else text

let terminal_style_tool_notice notice =
  let label = "tool_result:" in
  if String.starts_with ~prefix:label notice then
    let rest =
      String.sub notice (String.length label)
        (String.length notice - String.length label)
    in
    terminal_ansi "36" label ^ terminal_style_status rest
  else terminal_ansi "36" notice

let terminal_print_json json =
  print_endline (Yojson.Basic.pretty_to_string json);
  flush stdout

let terminal_print_state data =
  match State_report.entries data with
  | Some entries ->
    List.iter
      (fun (label, value) ->
        if !terminal_styling then
          let label = terminal_sanitize_notice label in
          let value = terminal_sanitize_notice value in
          print_endline (terminal_ansi "2" label ^ ": " ^ value)
        else
          print_endline
            (terminal_sanitize_notice (label ^ ": " ^ value)))
      entries;
    flush stdout
  | None -> terminal_print_json data

let terminal_content_block block =
  match block with
  | `Assoc fields -> (
    match List.assoc_opt "type" fields, List.assoc_opt "text" fields with
    | Some (`String "text"), Some (`String text) -> `Text text
    | _ -> `Json block)
  | _ -> `Json block

let terminal_print_content_text text =
  print_string text;
  if text = "" || text.[String.length text - 1] <> '\n' then print_newline ()

let terminal_print_message_content content =
  match content with
  | `String text -> terminal_print_content_text text
  | `List blocks ->
    List.iter
      (fun block ->
        match terminal_content_block block with
        | `Text text -> terminal_print_content_text text
        | `Json json -> print_endline (Yojson.Basic.to_string json))
      blocks
  | json -> print_endline (Yojson.Basic.to_string json)

let terminal_print_message_entry index message =
  match message with
  | `Assoc fields -> (
    match List.assoc_opt "role" fields, List.assoc_opt "content" fields with
    | Some (`String role), Some content ->
      let header =
        Printf.sprintf "[%d] %s" index (terminal_sanitize_notice role)
      in
      if !terminal_styling then print_endline (terminal_ansi "1;36" header)
      else print_endline header;
      terminal_print_message_content content
    | _ -> print_endline (Yojson.Basic.pretty_to_string message))
  | _ -> print_endline (Yojson.Basic.pretty_to_string message)

let terminal_print_messages data =
  match terminal_field "messages" data with
  | Some (`List []) ->
    print_endline "No messages.";
    flush stdout
  | Some (`List messages) ->
    List.iteri
      (fun index message -> terminal_print_message_entry (index + 1) message)
      messages;
    flush stdout
  | _ -> terminal_print_json data

let terminal_print_data_response ~command record =
  match terminal_field "success" record with
  | Some (`Bool false) -> terminal_print_error (terminal_error_text record)
  | Some (`Bool true) -> (
    match terminal_field "data" record with
    | Some data -> (
      match command with
      | Some "get_state" -> terminal_print_state data
      | Some "get_messages" -> terminal_print_messages data
      | _ -> terminal_print_json data)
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

let terminal_apply_state_title ~id response =
  if terminal_string_field "command" response = Some "get_state" then
    match terminal_field "success" response with
    | Some (`Bool true) -> (
      match terminal_field "data" response with
      | Some data -> (
        match terminal_string_field "sessionName" data with
        | Some name -> Terminal_title.set name
        | None -> Terminal_title.set id)
      | None -> ())
    | _ -> ()

let terminal_read_title connection ~id =
  match Rpc.send_request connection (`Assoc ["type", `String "get_state"]) with
  | Error _ -> ()
  | Ok () -> (
    match terminal_read_response connection with
    | Error _ -> ()
    | Ok response -> terminal_apply_state_title ~id response)

let terminal_get_state_data connection =
  match Rpc.send_request connection (`Assoc ["type", `String "get_state"]) with
  | Error error -> Error error
  | Ok () -> (
    match terminal_read_response connection with
    | Error error -> Error error
    | Ok response -> (
      match terminal_field "success" response with
      | Some (`Bool false) -> Error (terminal_error_text response)
      | Some (`Bool true) -> (
        match terminal_field "data" response with
        | Some data -> Ok data
        | None -> Error "RPC response has no data")
      | _ -> Error "RPC response has no success status"))

let terminal_request connection ~entry_id request =
  match Rpc.send_request connection request with
  | Error error -> Error error
  | Ok () -> (
    match terminal_read_response connection with
    | Error error -> Error error
    | Ok response ->
      if entry_id then terminal_print_entry_response response
      else
        terminal_print_data_response
          ~command:(terminal_string_field "type" request) response;
      Ok ())

let terminal_texts content =
  match content with
  | `String text -> [text]
  | `List blocks ->
    List.filter_map
      (fun block ->
        match terminal_content_block block with
        | `Text text -> Some text
        | `Json _ -> None)
      blocks
  | _ -> []

let terminal_message_texts record =
  match terminal_field "message" record with
  | Some message -> (match terminal_field "content" message with
                     | Some content -> terminal_texts content
                     | None -> [])
  | None -> []

type terminal_prompt_state = {
  mutable line_open : bool;
  mutable has_output : bool;
  mutable final_delta : bool;
  mutable agent_prefix_pending : bool;
  mutable accepted : bool;
  mutable rejected : string option;
}

let new_terminal_prompt_state () =
  { line_open = false; has_output = false; final_delta = false;
    agent_prefix_pending = !terminal_styling && terminal_agent_prefix () <> "";
    accepted = false; rejected = None }

let terminal_print_text state text =
  if text <> "" then (
    print_string text;
    state.has_output <- true;
    state.line_open <- text.[String.length text - 1] <> '\n';
    flush stdout)

let terminal_close_line state =
  if state.line_open then (
    print_newline ();
    state.line_open <- false;
    flush stdout)

let terminal_print_assistant_text state text =
  if text <> "" then (
    if !terminal_styling && state.agent_prefix_pending then (
      print_string (terminal_ansi "1;36" (terminal_agent_prefix ()));
      state.agent_prefix_pending <- false;
      flush stdout);
    terminal_print_text state text)

let terminal_print_deltas record state =
  List.iter
    (fun text ->
      if text <> "" then (
        terminal_print_assistant_text state text;
        state.final_delta <- true))
    (terminal_message_texts record)

let terminal_print_thinking record state =
  if !terminal_show_thinking then
    match terminal_string_field "text" record with
    | Some text when text <> "" ->
      terminal_close_line state;
      state.agent_prefix_pending <-
        !terminal_styling && terminal_agent_prefix () <> "";
      let suffix = if text.[String.length text - 1] = '\n' then "" else "\n" in
      let line = "thinking> " ^ text in
      if !terminal_styling then
        terminal_print_text state (terminal_ansi "2;35" line ^ suffix)
      else terminal_print_text state (line ^ suffix)
    | _ -> ()

let terminal_print_final_text record state =
  if not state.final_delta then
    List.iter (terminal_print_assistant_text state) (terminal_message_texts record);
  terminal_close_line state

let terminal_print_tool_result record state =
  terminal_close_line state;
  state.final_delta <- false;
  state.agent_prefix_pending <-
    !terminal_styling && terminal_agent_prefix () <> "";
  let notice =
    match terminal_string_field "summary" record with
    | Some summary when summary <> "" -> "tool_result: " ^ summary
    | _ -> (
      match terminal_string_field "toolName" record with
      | Some tool_name -> "tool_result: " ^ tool_name
      | None -> "tool_result")
  in
  let notice = terminal_sanitize_notice notice in
  if !terminal_styling then
    terminal_print_text state (terminal_style_tool_notice notice ^ "\n")
  else terminal_print_text state (notice ^ "\n")

let terminal_print_context_compacted record state =
  terminal_close_line state;
  state.final_delta <- false;
  state.agent_prefix_pending <-
    !terminal_styling && terminal_agent_prefix () <> "";
  let entry_id =
    match terminal_string_field "entryId" record with
    | Some value -> value
    | None -> "unknown"
  in
  let int_field name =
    match terminal_field name record with
    | Some (`Int value) -> value
    | _ -> 0
  in
  let notice =
    Printf.sprintf "context_compacted: %s keepUserTurns=%d messages=%d->%d"
      entry_id (int_field "keepUserTurns") (int_field "beforeMessages")
      (int_field "afterMessages")
  in
  let notice = terminal_sanitize_notice notice in
  if !terminal_styling then
    terminal_print_text state (terminal_ansi "36" notice ^ "\n")
  else terminal_print_text state (notice ^ "\n")

let terminal_settle_prompt state =
  terminal_close_line state;
  if state.has_output then print_newline ();
  flush stdout

let rec terminal_read_prompt connection state =
  match Rpc.read_line connection with
  | Error error -> Error error
  | Ok None -> Error "RPC server closed the connection"
  | Ok (Some line) ->
    (match Yojson.Basic.from_string line with
     | exception Yojson.Json_error message ->
       Error ("invalid RPC response: " ^ message)
     | record -> terminal_handle_prompt_record connection state record)

and terminal_handle_prompt_record connection state record =
  match terminal_field "type" record with
  | Some (`String "response") -> (
    match terminal_field "success" record with
    | Some (`Bool false) ->
      let error = terminal_error_text record in
      state.rejected <- Some error;
      terminal_print_error error;
      terminal_settle_prompt state;
      Ok ()
    | _ -> terminal_read_prompt connection state)
  | Some (`String "thinking_update") ->
    terminal_print_thinking record state;
    terminal_read_prompt connection state
  | Some (`String "message_update") ->
    terminal_print_deltas record state;
    terminal_read_prompt connection state
  | Some (`String "tool_result") ->
    terminal_print_tool_result record state;
    terminal_read_prompt connection state
  | Some (`String "context_compacted") ->
    terminal_print_context_compacted record state;
    terminal_read_prompt connection state
  | Some (`String "message_end") ->
    terminal_print_final_text record state;
    terminal_read_prompt connection state
  | Some (`String "request_error") ->
    terminal_close_line state;
    state.final_delta <- false;
    state.agent_prefix_pending <-
      !terminal_styling && terminal_agent_prefix () <> "";
    terminal_print_error (terminal_error_text record);
    terminal_read_prompt connection state
  | Some (`String "agent_settled") ->
    if terminal_field "aborted" record = Some (`Bool true) then (
      let error = terminal_error_text record in
      state.rejected <- Some error;
      terminal_print_error error)
    else state.accepted <- true;
    terminal_settle_prompt state;
    Ok ()
  | _ -> terminal_read_prompt connection state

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
  print_endline "Multi-line - end a line with \\ to continue";
  print_endline "/state - show session state";
  print_endline "/messages - show session messages";
  print_endline "/rollback ENTRY_ID - roll back to an entry";
  print_endline "/fork [ENTRY_ID [NEW_ID]] - fork the current session";
  print_endline "/context-edit TARGET FILE - replace message content";
  print_endline "/context-edit --delete TARGET - delete message content";
  print_endline "/thinking on|off - show or hide model reasoning";
  print_endline "/theme [light|dark] - show or set the colour theme";
  print_endline "/compact [N] - compact older context, keeping N user turns (default 1)";
  print_endline "/image [PATH... | clear] - stage, list, or clear prompt images";
  print_endline "/scratchpad - show the current scratchpad";
  print_endline "/help - show this help";
  print_endline "Ctrl-C - cancel the current generation and return to the prompt";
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

let terminal_image_root () =
  match Project.of_env () with
  | Error error -> Error error
  | Ok (Some attachment) -> Ok attachment.Project.directory
  | Ok None -> Ok (Sys.getcwd ())

let terminal_list_images pending =
  if !pending = [] then print_endline "No pending images."
  else
    List.iteri
      (fun index (path, image) ->
        Printf.printf "%d: %s %s\n" (index + 1) path (Image.placeholder image))
      !pending;
  flush stdout

let terminal_image_command ~pending paths =
  match paths with
  | [] ->
    terminal_list_images pending;
    Terminal_continue
  | ["clear"] ->
    pending := [];
    print_endline "Pending images cleared.";
    flush stdout;
    Terminal_continue
  | paths ->
    if List.length !pending + List.length paths > Image.max_images_per_message then (
      terminal_print_error
        (Printf.sprintf "a message exceeds %d images" Image.max_images_per_message);
      Terminal_continue)
    else
      match terminal_image_root () with
      | Error error ->
        terminal_print_error error;
        Terminal_continue
      | Ok root -> (
        let rec load acc = function
          | [] -> Ok (List.rev acc)
          | path :: rest -> (
            match Image.load_path ~root ~relative_only:false path with
            | Error error -> Error error
            | Ok image -> load ((path, image) :: acc) rest)
        in
        match load [] paths with
        | Error error ->
          terminal_print_error error;
          Terminal_continue
        | Ok loaded ->
          pending := !pending @ loaded;
          Printf.printf "Staged %d image(s); %d pending.\n"
            (List.length loaded) (List.length !pending);
          flush stdout;
          Terminal_continue)

let terminal_fork_command connection ~session_dir ~id args =
  let fork () =
    let* data = terminal_get_state_data connection in
    let* active =
      match terminal_field "isStreaming" data with
      | Some (`Bool active) -> Ok active
      | _ -> Error "RPC get_state response has no isStreaming status"
    in
    if active then Error "cannot fork while a prompt is active"
    else
      let* session = Store.read ~session_dir ~id in
      let* active_path = Session.active_path session in
      let default_entry_id =
        List.fold_left
          (fun latest (entry : Session.entry) ->
            match entry.Session.id with
            | Some entry_id -> Some entry_id
            | None -> latest)
          None active_path
      in
      let entry_id =
        match args with
        | entry_id :: _ -> Ok entry_id
        | [] -> (
          match default_entry_id with
          | Some entry_id -> Ok entry_id
          | None -> Error "cannot fork an empty session")
      in
      let* entry_id = entry_id in
      let new_id =
        match args with
        | [_; new_id] -> Ok new_id
        | _ -> Tui_sessions.fresh_id session_dir
      in
      let* new_id = new_id in
      let* _ = Store.fork ~session_dir ~source_id:id ~entry_id ~new_id in
      Ok new_id
  in
  match fork () with
  | Ok new_id ->
    print_endline new_id;
    flush stdout;
    Terminal_continue
  | Error error ->
    terminal_print_error error;
    Terminal_continue

let terminal_handle_slash connection ~session_dir ~id ~pending line =
  match terminal_words line with
  | ["/image"] -> terminal_image_command ~pending []
  | ["/image"; "clear"] -> terminal_image_command ~pending ["clear"]
  | "/image" :: "clear" :: _ ->
    terminal_print_error "invalid arguments for /image";
    Terminal_continue
  | "/image" :: paths -> terminal_image_command ~pending paths
  | ["/scratchpad"] -> (
    match Memory_runtime.scratchpad_display ~root:(Memory_runtime.root ()) with
    | Ok text ->
      String.split_on_char '\n' text
      |> List.map terminal_sanitize_notice
      |> String.concat "\n" |> print_endline;
      flush stdout;
      Terminal_continue
    | Error error ->
      terminal_print_error error;
      Terminal_continue)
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
  | ["/thinking"; "on"] ->
    terminal_show_thinking := true;
    print_endline "thinking: on";
    flush stdout;
    Terminal_continue
  | ["/thinking"; "off"] ->
    terminal_show_thinking := false;
    print_endline "thinking: off";
    flush stdout;
    Terminal_continue
  | ["/theme"] ->
    print_endline ("theme: " ^ Terminal_style.theme_name !terminal_theme);
    flush stdout;
    Terminal_continue
  | ["/theme"; value] -> (
    match Terminal_style.parse_theme value with
    | Some theme ->
      terminal_theme := theme;
      print_endline ("theme: " ^ Terminal_style.theme_name theme);
      flush stdout;
      Terminal_continue
    | None ->
      terminal_print_error "invalid arguments for /theme";
      Terminal_continue)
  | ["/compact"] ->
    terminal_continue_request connection ~entry_id:true
      (`Assoc ["type", `String "compact"])
  | ["/compact"; value] -> (
    match int_of_string_opt value with
    | Some keep_user_turns when keep_user_turns >= 0 ->
      terminal_continue_request connection ~entry_id:true
        (`Assoc ["type", `String "compact";
                 "keepUserTurns", `Int keep_user_turns])
    | _ ->
      terminal_print_error "keep count must be a non-negative integer";
      Terminal_continue)
  | ["/rollback"; target_id] when target_id <> "" ->
    terminal_continue_request connection ~entry_id:true
      (`Assoc ["type", `String "rollback"; "targetId", `String target_id])
  | "/fork" :: args ->
    if List.length args > 2 || List.exists (fun arg -> arg = "") args then (
      terminal_print_error "invalid arguments for /fork";
      Terminal_continue)
    else terminal_fork_command connection ~session_dir ~id args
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
           ["/quit"; "/help"; "/state"; "/messages"; "/thinking"; "/theme";
            "/rollback"; "/fork"; "/context-edit"; "/compact"; "/image";
            "/scratchpad"] ->
    terminal_print_error ("invalid arguments for " ^ command);
    Terminal_continue
  | command :: _ ->
    terminal_print_error ("unknown terminal command: " ^ command);
    Terminal_continue
  | [] -> Terminal_continue

let terminal_read_input ~stdin_is_tty () =
  let rec loop continuing acc =
    if stdin_is_tty then (
      let prompt = if continuing then "... " else terminal_input_prompt () in
      if !terminal_styling then print_string (terminal_prompt_ansi continuing prompt)
      else print_string prompt;
      flush stdout);
    match (try Some (input_line stdin) with End_of_file -> None) with
    | None ->
      if continuing then Error "unterminated multi-line input" else Ok None
    | Some line ->
      let length = String.length line in
      let continues = length > 0 && line.[length - 1] = '\\' in
      let content =
        if continues then String.sub line 0 (length - 1) else line
      in
      if not continuing && not continues && String.trim content = "" then
        loop false []
      else if continues then loop true (content :: acc)
      else
        let message = String.concat "\n" (List.rev (content :: acc)) in
        if String.trim message = "" then loop false []
        else Ok (Some message)
  in
  loop false []

let run_terminal ~session_dir ~id ~provider_model ~models_path ~profile ~thinking =
  let previous_sigint = Sys.signal Sys.sigint Sys.Signal_ignore in
  Fun.protect
    ~finally:(fun () -> Sys.set_signal Sys.sigint previous_sigint)
    (fun () ->
  match
    Rpc.open_connection_with_options ~session_dir ~id ~provider_model ~models_path ~profile
      ~thinking
  with
  | Error error -> Error error
  | Ok connection ->
    Terminal_title.set id;
    terminal_read_title connection ~id;
    let next_prompt = ref 0 in
    let pending = ref [] in
    let stdin_is_tty = try Unix.isatty Unix.stdin with _ -> false in
    if stdin_is_tty then
      print_endline "Multi-line: end a line with \\ to continue.";
    let rec loop () =
      match terminal_read_input ~stdin_is_tty () with
      | Error error -> Error error
      | Ok None -> Rpc.close_connection connection
      | Ok (Some line)
        when not (String.contains line '\n') && String.length line > 0
             && line.[0] = '/' -> (
        match terminal_handle_slash connection ~session_dir ~id ~pending line with
        | Terminal_quit -> Rpc.close_connection connection
        | Terminal_continue -> loop ()
        | Terminal_error error -> Error error)
      | Ok (Some line) ->
        incr next_prompt;
        let request_id = Printf.sprintf "terminal-%d" !next_prompt in
        let state = new_terminal_prompt_state () in
        let image_fields =
          if !pending = [] then []
          else
            ["images",
             `List (List.map (fun (_, image) -> Image.to_json image) !pending)]
        in
        let request =
          `Assoc
            (["id", `String request_id; "type", `String "prompt";
              "message", `String line] @ image_fields)
        in
        (match Rpc.send_request connection request with
         | Error error -> Error error
         | Ok () -> (
           match terminal_read_prompt connection state with
           | Ok () ->
             if state.accepted && state.rejected = None then pending := [];
             loop ()
           | Error error -> Error error))
    in
    Fun.protect
      ~finally:(fun () -> ignore (Rpc.close_connection connection))
      (fun () -> loop ()))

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

type shell_quote = Single_quote | Double_quote

let shell_words text =
  let length = String.length text in
  let buffer = Buffer.create length in
  let rec skip_space index =
    if index < length
       && (text.[index] = ' ' || text.[index] = '\t'
           || text.[index] = '\r' || text.[index] = '\n')
    then skip_space (index + 1)
    else index
  in
  let rec loop index quote escaped started acc =
    if index = length then (
      if escaped then Error "PAGER has an unfinished escape"
      else
        match quote with
        | Some _ -> Error "PAGER has an unterminated quote"
        | None ->
          if started then Ok (List.rev (Buffer.contents buffer :: acc))
          else Ok (List.rev acc))
    else
      let character = text.[index] in
      if escaped then (
        Buffer.add_char buffer character;
        loop (index + 1) quote false true acc)
      else
        match quote with
        | Some Single_quote ->
          if character = '\'' then loop (index + 1) None false true acc
          else (
            Buffer.add_char buffer character;
            loop (index + 1) quote false true acc)
        | Some Double_quote ->
          if character = '"' then loop (index + 1) None false true acc
          else if character = '\\' then loop (index + 1) quote true true acc
          else (
            Buffer.add_char buffer character;
            loop (index + 1) quote false true acc)
        | None ->
          if character = ' ' || character = '\t' || character = '\r'
             || character = '\n'
          then (
            if started then (
              let word = Buffer.contents buffer in
              Buffer.clear buffer;
              loop (skip_space (index + 1)) None false false (word :: acc))
            else loop (skip_space (index + 1)) None false false acc)
          else if character = '\'' then
            loop (index + 1) (Some Single_quote) false true acc
          else if character = '"' then
            loop (index + 1) (Some Double_quote) false true acc
          else if character = '\\' then loop (index + 1) None true true acc
          else (
            Buffer.add_char buffer character;
            loop (index + 1) None false true acc)
  in
  loop 0 None false false []

let page_markdown markdown =
  let path = Filename.temp_file "boilerplate-view" ".md" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin path in
      output_string channel markdown;
      close_out channel;
      let pager =
        match Sys.getenv_opt "PAGER" with Some pager -> pager | None -> "less"
      in
      match shell_words pager with
      | Error error -> Error error
      | Ok [] -> Error "PAGER is empty"
      | Ok pager_words ->
        let* status = Boilerplate.Process.run (pager_words @ [path]) in
        if status = 0 then Ok ()
        else Error (Printf.sprintf "pager exited with status %d" status))

let search_sessions session_dir pattern =
  match
    Boilerplate.Process.run ["rg"; "--fixed-strings"; "--glob"; "*.jsonl"; "--"; pattern; session_dir]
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
          let id = Filename.remove_extension name in
          if id <> name && Store.valid_id id then print_endline id)
      entries;
    Ok ()
  with Sys_error message -> Error message

let validate_profile_name value =
  if Model_profile.valid_name value then Ok ()
  else Error ("invalid profile name " ^ value)

let validate_thinking_level value =
  if Model_profile.valid_thinking value then Ok ()
  else Error "thinking must be off|minimal|low|medium|high|xhigh|max"

let parse_rpc_options arguments =
  let default_provider_model =
    match Sys.getenv_opt "BOILERPLATE_MODEL" with
    | Some model when model <> "" -> Some model
    | _ -> None
  in
  let default_profile =
    match Sys.getenv_opt "BOILERPLATE_PROFILE" with
    | Some profile when profile <> "" -> Some profile
    | _ -> None
  in
  let default_models_path =
    match Sys.getenv_opt "BOILERPLATE_MODELS" with
    | Some path when path <> "" -> Some path
    | _ -> None
  in
  let rec loop id provider_model models_path profile thinking = function
    | [] ->
      let* id =
        match id with
        | Some id -> Ok id
        | None -> Boilerplate.Session_id.of_directory (Sys.getcwd ())
      in
      let* provider_model =
        match provider_model with
        | Some model -> Ok model
        | None when profile <> None -> Ok ""
        | None -> (
          match default_provider_model with
          | Some model -> Ok model
          | None ->
            Error
              "no default model configured: use --provider-model, --profile, or set [models] default/profile")
      in
      let* models_path =
        match models_path with
        | Some path -> Ok path
        | None ->
          Error
            "no model registry configured: use --models-path or set [models] registry"
      in
      Ok (id, provider_model, models_path, profile, thinking)
    | "--id" :: value :: rest ->
      let* () = require_non_empty "--id" value in
      loop (Some value) provider_model models_path profile thinking rest
    | "--provider-model" :: value :: rest ->
      let* () = require_non_empty "--provider-model" value in
      loop id (Some value) models_path profile thinking rest
    | "--models-path" :: value :: rest ->
      let* () = require_non_empty "--models-path" value in
      loop id provider_model (Some value) profile thinking rest
    | "--profile" :: value :: rest ->
      let* () = require_non_empty "--profile" value in
      let* () = validate_profile_name value in
      loop id provider_model models_path (Some value) thinking rest
    | "--thinking" :: value :: rest ->
      let* () = require_non_empty "--thinking" value in
      let* () = validate_thinking_level value in
      loop id provider_model models_path profile (Some value) rest
    | _ -> Error "invalid RPC options"
  in
  loop None None default_models_path default_profile None arguments

let split_rpc_options arguments =
  let rec loop acc = function
    | [] -> (List.rev acc, [])
    | ((("--id" | "--provider-model" | "--models-path" | "--profile" | "--thinking") as option) :: value :: rest) ->
      let options, prompt = loop (value :: option :: acc) rest in
      (options, prompt)
    | (("--id" | "--provider-model" | "--models-path" | "--profile" | "--thinking") as option) :: rest ->
      loop (option :: acc) rest
    | first :: rest -> (List.rev acc, first :: rest)
  in
  loop [] arguments

type model_options = {
  option_provider_model : string option;
  option_models_path : string option;
  option_profile : string option;
  option_thinking : string option;
}

type model_command = {
  command_id : string;
  provider_model : string;
  models_path : string option;
  profile : string option;
  thinking : string option;
  prompt : string;
}

let empty_model_options : model_options =
  { option_provider_model = None; option_models_path = None; option_profile = None;
    option_thinking = None }

let parse_model_options (options : model_options) arguments =
  let rec loop options = function
    | [] -> Ok (options, [])
    | (option :: value :: rest)
      when List.mem option
             ["--provider-model"; "--models-path"; "--profile"; "--thinking"] ->
      let* () = require_non_empty option value in
      let options =
        match option with
        | "--provider-model" -> { options with option_provider_model = Some value }
        | "--models-path" -> { options with option_models_path = Some value }
        | "--profile" -> (
          match validate_profile_name value with
          | Error error -> raise (Usage error)
          | Ok () -> { options with option_profile = Some value })
        | "--thinking" -> (
          match validate_thinking_level value with
          | Error error -> raise (Usage error)
          | Ok () -> { options with option_thinking = Some value })
        | _ -> options
      in
      loop options rest
    | option :: _
      when List.mem option
             ["--provider-model"; "--models-path"; "--profile"; "--thinking"] ->
      Error (option ^ " requires a value")
    | rest -> Ok (options, rest)
  in
  loop options arguments

let parse_model_command command_name arguments =
  let* options, rest = parse_model_options empty_model_options arguments in
  match rest with
  | [] -> Error (command_name ^ " requires id and prompt")
  | command_id :: rest -> (
    let* options, words = parse_model_options options rest in
    if words = [] then Error (command_name ^ " requires id and prompt")
    else
      let default_selected =
        options.option_provider_model <> None || options.option_profile <> None
        || (match Sys.getenv_opt "BOILERPLATE_MODEL" with
           | Some value when value <> "" -> true
           | _ -> false)
        || (match Sys.getenv_opt "BOILERPLATE_PROFILE" with
           | Some value when value <> "" -> true
           | _ -> false)
      in
      let first = List.hd words in
      let legacy_provider =
        options.option_provider_model = None
        && (String.contains first '/'
            || (first = "" && List.length words >= 2)
            || (List.length words >= 2 && not default_selected))
      in
      let positional_provider, prompt_words =
        if legacy_provider then Some first, List.tl words else None, words
      in
      let* provider_model =
        match positional_provider, options.option_provider_model with
        | Some value, _ ->
          let* () = require_non_empty "provider model" value in
          Ok value
        | None, Some value -> Ok value
        | None, None -> (
          if options.option_profile <> None then Ok ""
          else
            match Sys.getenv_opt "BOILERPLATE_PROFILE" with
            | Some profile when profile <> "" -> Ok ""
            | _ -> (
              match Sys.getenv_opt "BOILERPLATE_MODEL" with
              | Some model when model <> "" -> Ok model
              | _ -> Ok ""))
      in
      let* () =
        if prompt_words = [] then Error (command_name ^ " requires id and prompt")
        else Ok ()
      in
      Ok
        { command_id;
          provider_model;
          models_path = options.option_models_path;
          profile = options.option_profile;
          thinking = options.option_thinking;
          prompt = join_words prompt_words })

let session_commands =
  [ "new"; "append"; "continue"; "run"; "run-tools"; "rpc"; "rpc-client";
    "terminal"; "tui"; "shell"; "show"; "page"; "search"; "fork"; "rollback";
    "context-edit"; "branch-summary"; "custom-message"; "compact";
    "compact-auto"; "import-pi"; "list" ]

let ensure_command_session_dir session_dir = function
  | command :: _ when List.mem command session_commands ->
    Store.ensure_session_dir ~session_dir
  | _ -> Ok ()

let validate_read_only_env () =
  match Sys.getenv_opt "BOILERPLATE_PROJECT_READ_ONLY" with
  | None | Some "" -> Ok ()
  | Some value -> Result.map (fun _ -> ()) (Project.parse_read_only value)

let configure_project ~command selection =
  let is_session =
    match command with
    | command :: _ -> List.mem command session_commands
    | [] -> false
  in
  match selection with
  | Some selection -> (
    let* directory = Project.canonical_directory selection.directory in
    let attachment =
      { Project.directory = directory; read_only = selection.read_only }
    in
    Project.set_env attachment;
    Ok ())
  | None -> (
    let* () = validate_read_only_env () in
    if not is_session then Ok ()
    else
      let* project = Project.of_env () in
      let* attachment =
        match project with
        | Some attachment -> Ok attachment
        | None ->
          let* directory = Project.canonical_directory (Sys.getcwd ()) in
          let* read_only =
            match Sys.getenv_opt "BOILERPLATE_PROJECT_READ_ONLY" with
            | None | Some "" -> Ok false
            | Some value -> Project.parse_read_only value
          in
          Ok { Project.directory; read_only }
      in
      Project.set_env attachment;
      Ok ())

let rec parse_terminal_thinking_options selected = function
  | [] -> Ok (selected, [])
  | "--show-thinking" :: rest -> (
    match selected with
    | Some _ -> Error "duplicate terminal thinking option"
    | None -> parse_terminal_thinking_options (Some true) rest)
  | "--hide-thinking" :: rest -> (
    match selected with
    | Some _ -> Error "duplicate terminal thinking option"
    | None -> parse_terminal_thinking_options (Some false) rest)
  | argument :: rest -> (
    match parse_terminal_thinking_options selected rest with
    | Error error -> Error error
    | Ok (selected, arguments) -> Ok (selected, argument :: arguments))

let execute session_dir = function
  | "rpc-client" :: arguments -> (
    let option_arguments, prompt_words = split_rpc_options arguments in
    match parse_rpc_options option_arguments with
    | Error error -> Error error
    | Ok (id, provider_model, models_path, profile, thinking) -> (
      if prompt_words = [] then Error "rpc-client requires a prompt"
      else
        let* _ =
          Rpc.client_with_callback_and_options ~on_line:(fun line ->
              print_endline line;
              flush stdout)
            ~session_dir ~id ~provider_model ~models_path ~profile ~thinking
            ~prompt:(join_words prompt_words)
        in
        Ok ()))

  | "rpc" :: arguments -> (
    match parse_rpc_options arguments with
    | Error error -> Error error
    | Ok (id, provider_model, models_path, profile, thinking) ->
      Rpc.serve_with_options ~session_dir ~id ~provider_model ~models_path ~profile
        ~thinking)

  | "tui" :: arguments ->
    let* () = Tui.require_tty () in
    let* _ = configured_terminal_color_mode () in
    (match parse_terminal_thinking_options None arguments with
    | Error error -> Error error
    | Ok (selected_show_thinking, arguments) -> (
      match configured_terminal_show_thinking () with
      | Error error -> Error error
      | Ok configured_show_thinking -> (
        let show_thinking =
          match selected_show_thinking with
          | Some enabled -> enabled
          | None -> configured_show_thinking
        in
        match parse_rpc_options arguments with
        | Error error -> Error error
        | Ok (id, provider_model, models_path, profile, thinking) ->
          Tui.run
            { Tui.session_dir; id; provider_model; models_path; profile; thinking;
              show_thinking })))

  | "terminal" :: arguments -> (
    match parse_terminal_thinking_options None arguments with
    | Error error -> Error error
    | Ok (selected_show_thinking, arguments) -> (
      match configured_terminal_color_mode (), configured_terminal_show_thinking () with
      | Error error, _ | _, Error error -> Error error
      | Ok mode, Ok configured_show_thinking ->
        terminal_theme := Terminal_style.default_theme;
        terminal_styling := terminal_mode_enables_color mode;
        terminal_show_thinking :=
          (match selected_show_thinking with
           | Some enabled -> enabled
           | None -> configured_show_thinking);
        (match parse_rpc_options arguments with
         | Error error -> Error error
         | Ok (id, provider_model, models_path, profile, thinking) ->
           run_terminal ~session_dir ~id ~provider_model ~models_path ~profile ~thinking)))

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
  | "run-tools" :: "--stream" :: arguments ->
    let* command = parse_model_command "run-tools --stream" arguments in
    let* models_path =
      match command.models_path with
      | Some path -> Ok path
      | None -> configured_models_path ()
    in
    let* run =
      Runner.run_tools_with_options ~profile:command.profile ~thinking:command.thinking
        ~on_text_delta:(fun delta ->
          print_string delta;
          flush stdout)
        ~on_tool_result:(fun _ -> ()) ~session_dir ~id:command.command_id
        ~provider_model:command.provider_model ~models_path ~prompt:command.prompt
    in
    (match run.Runner.error with
     | Some error -> Error error
     | None -> (
       match run.Runner.reply with
       | Some _ -> Ok ()
       | None -> Error "tool run ended without a reply"))
  | "run-tools" :: arguments ->
    let* command = parse_model_command "run-tools" arguments in
    let* models_path =
      match command.models_path with
      | Some path -> Ok path
      | None -> configured_models_path ()
    in
    let* run =
      Runner.run_tools_detailed_with_options ~profile:command.profile
        ~thinking:command.thinking ~session_dir ~id:command.command_id
        ~provider_model:command.provider_model ~models_path ~prompt:command.prompt
    in
    (match run.Runner.error with
     | Some error -> Error error
     | None -> (
       match run.Runner.reply with
       | Some reply ->
         print_endline reply;
         Ok ()
       | None -> Error "tool run ended without a reply"))
  | "run" :: arguments ->
    let* command = parse_model_command "run" arguments in
    let* models_path =
      match command.models_path with
      | Some path -> Ok path
      | None -> configured_models_path ()
    in
    let* reply =
      Runner.run_selected ~profile:command.profile ~thinking:command.thinking
        ~session_dir ~id:command.command_id ~provider_model:command.provider_model
        ~models_path ~prompt:command.prompt
    in
    print_endline reply;
    Ok ()
  | "shell" :: id :: words when words <> [] ->
    let* result =
      Tool.execute ~session_dir ~id ~argv:(Util.bash_argv (join_words words))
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
      match Sys.getenv_opt "BOILERPLATE_SKILLS" with
      | Some root when root <> "" -> root
      | _ -> "./skills"
    in
    let* names = Inputs.list_skills ~root in
    List.iter print_endline names;
    Ok ()
  | ["skill"; name] ->
    let root =
      match Sys.getenv_opt "BOILERPLATE_SKILLS" with
      | Some root when root <> "" -> root
      | _ -> "./skills"
    in
    let* text = Inputs.read_skill ~root ~name in
    print_string text;
    Ok ()
  | ["memory"; relative_path] ->
    let root =
      match Sys.getenv_opt "BOILERPLATE_MEMORY" with
      | Some root when root <> "" -> root
      | _ -> "./memory"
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
  | ["session-index"; "rebuild"] ->
    let* summary = Session_index.rebuild ~session_dir in
    print_endline summary;
    Ok ()
  | ["list"] -> list_sessions session_dir
  | _ -> raise (Usage "invalid command or arguments")

let () =
  Model.set_attempt_error_listener terminal_print_error;
  try
    let arguments = List.tl (Array.to_list Sys.argv) in
    let selection, command = parse_global empty_global_selection arguments in
    apply_cli_environment selection;
    (match Config.apply ?path:selection.config_path () with
     | Error error ->
       prerr_endline error;
       exit 1
     | Ok _ ->
       let session_dir =
         match selection.session_dir with
         | Some directory -> directory
         | None -> (
           match Sys.getenv_opt "BOILERPLATE_SESSION_DIR" with
           | Some directory when directory <> "" -> directory
           | _ -> "./sessions")
       in
       Unix.putenv "BOILERPLATE_SESSION_DIR" session_dir;
       match ensure_command_session_dir session_dir command with
       | Error error ->
         prerr_endline error;
         exit 1
       | Ok () -> (
         match configure_project ~command selection.project with
         | Error error ->
           prerr_endline error;
           exit 1
         | Ok () -> (
           match execute session_dir command with
           | Ok () -> ()
           | Error error ->
             (match command with
              | "terminal" :: _ -> terminal_print_error error
              | _ -> prerr_endline error);
             exit 1)))
  with
  | Help -> help ()
  | Show_version -> print_endline Version.version
  | Usage message ->
    prerr_endline message;
    usage ();
    exit 2
  | Sys_error message ->
    prerr_endline message;
    exit 1
