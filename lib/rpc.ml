let ( let* ) = Result.bind



let write_record record =
  try
    print_string (Yojson.Basic.to_string record);
    print_newline ();
    flush stdout;
    Ok ()
  with exn -> Error (Printexc.to_string exn)

let with_id id fields =
  match id with
  | Some id -> ("id", `String id) :: fields
  | None -> fields

let response id command success data =
  let fields =
    ["type", `String "response"; "command", `String command; "success", `Bool success]
    @ (match data with
       | `Data data -> ["data", data]
       | `Error error -> ["error", `String error])
  in
  write_record (`Assoc (with_id id fields))

let event record = write_record record

let tool_result_event call_id tool_name details =
  let fields =
    ["type", `String "tool_result"; "toolCallId", `String call_id;
     "toolName", `String tool_name]
  in
  match details with
  | Some details -> `Assoc (fields @ ["details", details])
  | None -> `Assoc fields

let message_json (message : Context.message) =
  let fields =
    ["role", `String message.Context.role; "content", message.Context.content]
  in
  match message.Context.details with
  | Some details -> `Assoc (fields @ ["details", details])
  | None -> `Assoc fields

let handle_get_state ~session_dir ~id ~provider_model ~prompt_active command =
  let* _ = Store.read ~session_dir ~id in
  let session_file = Store.session_path session_dir id in
  let provider, model_id =
    match String.index_opt provider_model '/' with
    | Some index ->
      let provider = String.sub provider_model 0 index in
      let model_id =
        String.sub provider_model (index + 1)
          (String.length provider_model - index - 1)
      in
      if provider = "" || model_id = "" then ("unknown", "unknown")
      else (provider, model_id)
    | None -> ("unknown", "unknown")
  in
  let data =
    `Assoc
      ["sessionId", `String id; "sessionFile", `String session_file;
       "model", `Assoc ["provider", `String provider; "modelId", `String model_id];
       "isStreaming", `Bool !prompt_active]
  in
  response (Util.string_field "id" command) "get_state" true (`Data data)

let handle_get_messages ~session_dir ~id command =
  let* session = Store.read ~session_dir ~id in
  let* messages = Context.messages session in
  let data = `Assoc ["messages", `List (List.map message_json messages)] in
  response (Util.string_field "id" command) "get_messages" true (`Data data)

let handle_prompt ~session_dir ~id ~provider_model ~models_path ~prompt_active command =
  let* message =
    match Util.string_field "message" command with
    | Some message -> Ok message
    | None -> Error "prompt command requires a message string"
  in
  let* _ = Store.read ~session_dir ~id in
  let* () =
    response (Util.string_field "id" command) "prompt" true
      (`Data (`Assoc ["disposition", `String "started"]))
  in
  let* () =
    event
      (`Assoc
        ["type", `String "message_start";
         "message", `Assoc ["role", `String "user"; "content", `String message]])
  in
  prompt_active := true;
  let settled = ref false in
  let settle aborted error =
    if not !settled then (
      settled := true;
      let fields =
        ["type", `String "agent_settled"; "aborted", `Bool aborted]
        @ (match error with
           | Some error -> ["error", `String error]
           | None -> [])
      in
      event (`Assoc fields)
    ) else Ok ()
  in
  Fun.protect
    ~finally:(fun () ->
      prompt_active := false;
      ignore (settle true (Some "prompt ended without settlement")))
    (fun () ->
      try
        let result =
          Runner.run_tools_with_callback
            ~on_text_delta:(fun delta ->
              ignore
                (event
                   (`Assoc
                     ["type", `String "message_update";
                      "message",
                      `Assoc
                        ["role", `String "assistant";
                         "content",
                         `List [`Assoc ["type", `String "text"; "text", `String delta]]]])))
            ~on_tool_result:(fun (call_id, tool_name, details) ->
              ignore (event (tool_result_event call_id tool_name details)))
            ~session_dir ~id ~provider_model ~models_path ~prompt:message
        in
        match result with
        | Ok run -> (
          match run.error with
          | Some error -> settle true (Some error)
          | None ->
            let reply =
              match run.reply with
              | Some reply -> reply
              | None -> ""
            in
            let* () =
              event
                (`Assoc
                  ["type", `String "message_end";
                   "message", `Assoc ["role", `String "assistant";
                                      "content", `List [`Assoc ["type", `String "text"; "text", `String reply]]]])
            in
            settle false None)
        | Error error -> settle true (Some error)
      with exn -> settle true (Some (Printexc.to_string exn)))

let handle_command ~session_dir ~id ~provider_model ~models_path ~prompt_active command =
  match Util.string_field "type" command with
  | Some "get_state" ->
    handle_get_state ~session_dir ~id ~provider_model ~prompt_active command
  | Some "get_messages" -> handle_get_messages ~session_dir ~id command
  | Some "prompt" ->
    handle_prompt ~session_dir ~id ~provider_model ~models_path ~prompt_active command
  | _ -> response (Util.string_field "id" command) "unknown" false (`Error "unknown command")

let handle_command_safely ~session_dir ~id ~provider_model ~models_path ~prompt_active command =
  try
    match handle_command ~session_dir ~id ~provider_model ~models_path ~prompt_active command with
    | Ok () -> Ok ()
    | Error error ->
      let command_name =
        match Util.string_field "type" command with
        | Some name -> name
        | None -> "unknown"
      in
      response (Util.string_field "id" command) command_name false (`Error error)
  with exn ->
    let command_name =
      match Util.string_field "type" command with
      | Some name -> name
      | None -> "unknown"
    in
    response (Util.string_field "id" command) command_name false
      (`Error (Printexc.to_string exn))

let error_text record =
  match Util.string_field "error" record with
  | Some error -> error
  | None -> "RPC command failed"

let check_response output =
  let rec loop = function
    | [] -> Ok ()
    | line :: rest -> (
      let* record =
        try Ok (Yojson.Basic.from_string line) with Yojson.Json_error message -> Error message
      in
      match Util.field "type" record with
      | Some (`String "response") -> (
        match Util.field "success" record with
        | Some (`Bool false) -> Error (error_text record)
        | _ -> loop rest)
      | Some (`String "agent_settled") -> (
        match Util.field "aborted" record with
        | Some (`Bool true) -> Error (error_text record)
        | _ -> loop rest)
      | _ -> loop rest)
  in
  loop (String.split_on_char '\n' output |> List.filter (fun line -> line <> ""))

let max_rpc_output_bytes = 1_048_576
let output_truncated_marker = "\n[output truncated]"

let read_all_with_callback on_line channel =
  let buffer = Buffer.create 4096 in
  let content_limit = max_rpc_output_bytes - String.length output_truncated_marker in
  let rec drain () =
    try
      let line = input_line channel in
      on_line line;
      drain ()
    with End_of_file -> ()
  in
  let rec loop total =
    if total >= content_limit then (
      Buffer.add_string buffer output_truncated_marker;
      drain ();
      Buffer.contents buffer)
    else
      try
        let line = input_line channel in
        on_line line;
        let remaining = content_limit - total in
        if String.length line + 1 <= remaining then (
          Buffer.add_string buffer line;
          Buffer.add_char buffer '\n';
          loop (total + String.length line + 1)
        ) else (
          Buffer.add_string buffer (String.sub line 0 remaining);
          Buffer.add_string buffer output_truncated_marker;
          drain ();
          Buffer.contents buffer)
      with End_of_file -> Buffer.contents buffer
  in
  loop 0

let read_all channel = read_all_with_callback (fun _ -> ()) channel

let client_with_callback ~on_line ~session_dir ~id ~provider_model ~models_path ~prompt =
  let spawned = ref None in
  try
    let executable =
      match Sys.getenv_opt "OCAML_AGENT_BIN" with
      | Some path -> path
      | None -> Sys.executable_name
    in
    let arguments =
      [| executable; "rpc"; "--session-dir"; session_dir; "--id"; id;
         "--provider-model"; provider_model; "--models-path"; models_path |]
    in
    let server_out, server_in, server_err =
      Unix.open_process_args_full executable arguments (Unix.environment ())
    in
    spawned := Some (server_out, server_in, server_err);
    let command =
      `Assoc ["id", `String "prompt-1"; "type", `String "prompt";
              "message", `String prompt]
    in
    output_string server_in (Yojson.Basic.to_string command);
    output_char server_in '\n';
    flush server_in;
    close_out server_in;
    let output = read_all_with_callback on_line server_out in
    let errors = read_all server_err in
    let status = Unix.close_process_full (server_out, server_in, server_err) in
    spawned := None;
    match status with
    | Unix.WEXITED 0 -> (
      match check_response output with
      | Ok () -> Ok output
      | Error error -> Error error)
    | _ -> Error (if output = "" then errors else output ^ errors)
  with exn ->
    (match !spawned with
     | Some channels ->
       (try ignore (Unix.close_process_full channels) with _ -> ())
     | None -> ());
    Error (Printexc.to_string exn)

let client ~session_dir ~id ~provider_model ~models_path ~prompt =
  client_with_callback ~on_line:(fun _ -> ()) ~session_dir ~id ~provider_model
    ~models_path ~prompt

let serve ~session_dir ~id ~provider_model ~models_path =
  let prompt_active = ref false in
  let rec loop () =
    try
      let line = input_line stdin in
      match Yojson.Basic.from_string line with
      | exception Yojson.Json_error message ->
        ignore (response None "parse" false (`Error message));
        loop ()
      | command ->
        ignore
          (handle_command_safely ~session_dir ~id ~provider_model ~models_path
             ~prompt_active command);
        loop ()
    with
    | End_of_file -> Ok ()
    | exn -> Error (Printexc.to_string exn)
  in
  loop ()
