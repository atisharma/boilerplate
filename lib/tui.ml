type options = {
  session_dir : string;
  id : string;
  provider_model : string;
  models_path : string;
  profile : string option;
  thinking : string option;
  show_thinking : bool;
  resume : bool;
}

type submission_kind = Prompt | Steer | Follow_up

type submission = {
  text : string;
  images : Tui_images.t;
}

type selector =
  | Resume of Tui_sessions.selector
  | Entry of Tui_entries.selector

type history_browse = {
  index : int;
  draft : string;
  recalled : string;
}

type runtime = {
  options : options;
  mutable connection : Rpc.connection;
  state : Tui_state.t;
  editor : Tui_editor.t;
  mutable history : history_browse option;
  mutable images : Tui_images.t;
  mutable next_request : int;
  mutable quit : bool;
  mutable server_eof : bool;
  mutable error_eof : bool;
  mutable server_errors : string;
  mutable fatal_error : string option;
  mutable scroll : int;
  mutable follow_bottom : bool;
  mutable pending_switch : string option;
  mutable selector : selector option;
  mutable entry_selector_title : string option;
  mutable pending_fork : (string option * string option) option;
  mutable pending_entry_action : [ `Fork | `Rollback ] option;
  mutable paste : bool;
  mutable last_submission : string;
  submissions : (string, submission) Hashtbl.t;
  pending_rollbacks : (string, string) Hashtbl.t;
  state_notices : (string, string) Hashtbl.t;
  mutable cancel_requested : bool;
  mutable quit_after_settlement : bool;
  mutable transcript_height : int;
  mutable needs_draw : bool;
  mutable transcript_cache : Tui_view.transcript_cache;
  color : bool;
  mutable theme : Terminal_style.theme;
  mutable spinner_frame : int;
  mutable spinner_deadline : float;
}

let clear_history runtime = runtime.history <- None

let sync_history runtime =
  match runtime.history with
  | Some browse when Tui_editor.text runtime.editor <> browse.recalled ->
    clear_history runtime
  | _ -> ()

let help_text =
  "Enter: prompt while idle, steer while generating; Ctrl-F: follow_up while generating\n\
   Ctrl-F while idle is ignored\n\
   Alt-Enter: insert a newline\n\
   Up/Down: move in the editor; Ctrl-Up/Down or PageUp/PageDown: scroll transcript\n\
   Ctrl-P/Ctrl-N: previous/next user message; Up/Down remain editor movement\n\
   Home/End: line; Ctrl-A/Ctrl-E: line; Ctrl-B: left; Ctrl-Home/Ctrl-End: buffer\n\
   Ctrl-K/Ctrl-U: kill line; Ctrl-Y: paste killed text; Ctrl-W: delete word\n\
   Ctrl-C or Esc: cancel generation, or clear the editor while idle; Ctrl-D: quit\n\
   Ctrl-T: toggle thinking; F1: help; Ctrl-L: redraw and refresh the footer; Ctrl-Z: undo\n\
   Bracketed paste: Enter inserts a newline until the paste ends\n\
   /resume selector: Up/Down or j/k choose, n new session, Right/Left expand/collapse, Enter reconnect, Esc cancel\n\
   Entry selector: Up/Down or j/k choose, PageUp/PageDown scroll, Right expand, Left collapse, Enter select, Esc cancel\n\
   /state /cost /subagents /todo /messages /compact [N] /thinking on|off /wrap [on|off] /theme [light|dark]\n\
   /image [PATH...|clear] /scratchpad\n\
   /new /resume /fork [ENTRY_ID [NEW_ID]] /rollback [ENTRY_ID] /name [NAME] /help /quit"

let terminal_color () =
  let mode =
    match Sys.getenv_opt "BOILERPLATE_COLOR" with
    | Some value -> (
      match String.lowercase_ascii (String.trim value) with
      | "always" | "true" | "on" | "yes" -> Terminal_style.Always
      | "never" | "false" | "off" | "no" -> Terminal_style.Never
      | _ -> Terminal_style.Auto)
    | None -> Terminal_style.Auto
  in
  let stdout_isatty = try Unix.isatty Unix.stdout with _ -> false in
  Terminal_style.color_enabled ~mode ~stdout_isatty
    ~term:(Sys.getenv_opt "TERM") ~no_color:(Sys.getenv_opt "NO_COLOR")

let create_runtime (options : options) (connection : Rpc.connection) =
  let state = Tui_state.create ~session_id:options.id ~show_thinking:options.show_thinking in
  { options; connection; state; editor = Tui_editor.create (); history = None;
    images = Tui_images.empty;
    next_request = 0; quit = false; server_eof = false; error_eof = false;
    server_errors = ""; fatal_error = None; scroll = 0; follow_bottom = true;
    pending_switch = None; selector = None; entry_selector_title = None;
    pending_fork = None; pending_entry_action = None;
    paste = false; last_submission = "";
    submissions = Hashtbl.create 16; pending_rollbacks = Hashtbl.create 4;
    state_notices = Hashtbl.create 4;
    cancel_requested = false;
    quit_after_settlement = false; transcript_height = 0;
    needs_draw = true;
    transcript_cache = Tui_view.transcript_cache_empty ();
    color = terminal_color ();
    theme = Terminal_style.default_theme; spinner_frame = 0;
    spinner_deadline = 0.0 }

let state runtime = runtime.state
let theme runtime = runtime.theme
let editor runtime = runtime.editor
let images runtime = runtime.images
let connection runtime = runtime.connection
let error_eof runtime = runtime.error_eof
let server_errors runtime = runtime.server_errors
let redraw_requested runtime = runtime.needs_draw
let mark_drawn runtime = runtime.needs_draw <- false

let request_id runtime =
  runtime.next_request <- runtime.next_request + 1;
  Printf.sprintf "tui-%d" runtime.next_request

let send runtime request =
  match Rpc.send_request runtime.connection request with
  | Ok () -> true
  | Error error ->
    Tui_state.add_error runtime.state error;
    runtime.needs_draw <- true;
    false

let resolve_submission runtime id = Hashtbl.remove runtime.submissions id

let resolve_all_submissions runtime = Hashtbl.clear runtime.submissions

let restore_editor_text runtime text =
  let current = Tui_editor.text runtime.editor in
  let restored =
    if current = "" then text
    else if current = text then current
    else text ^ "\n" ^ current
  in
  if restored <> current then (
    clear_history runtime;
    Tui_editor.set_text runtime.editor restored);
  runtime.needs_draw <- true

let restore_submission runtime id =
  match Hashtbl.find_opt runtime.submissions id with
  | Some submission ->
    Hashtbl.remove runtime.submissions id;
    if not runtime.cancel_requested then (
      restore_editor_text runtime submission.text;
      match Tui_images.merge submission.images runtime.images with
      | Ok images -> runtime.images <- images
      | Error error ->
        Tui_state.add_error runtime.state ("could not restore images: " ^ error))
  | _ -> ()

let handle_submission_response runtime record =
  match record with
  | `Assoc fields -> (
    let id =
      match List.assoc_opt "id" fields with Some (`String value) -> Some value | _ -> None
    in
    let command =
      match List.assoc_opt "command" fields with
      | Some (`String value) -> Some value
      | _ -> None
    in
    let success =
      match List.assoc_opt "success" fields with Some (`Bool value) -> Some value | _ -> None
    in
    match id, command, success with
    | Some id, Some ("prompt" | "steer" | "follow_up"), Some false ->
      restore_submission runtime id
    | Some id, Some ("steer" | "follow_up"), Some true ->
      (match Hashtbl.find_opt runtime.submissions id with
       | Some submission ->
         Tui_state.add_entry runtime.state Tui_state.User submission.text
       | None -> ());
      resolve_submission runtime id
    | Some id, Some "prompt", Some true -> resolve_submission runtime id
    | _ -> ())
  | _ -> ()

let send_state ?(notify=false) runtime =
  let id = request_id runtime in
  if notify then Hashtbl.replace runtime.state_notices id "get_state";
  if not (send runtime (Tui_state.get_state_request ~id)) then
    Hashtbl.remove runtime.state_notices id

let send_cost runtime =
  let id = request_id runtime in
  Hashtbl.replace runtime.state_notices id "get_cost";
  if not (send runtime (Tui_state.get_cost_request ~id)) then
    Hashtbl.remove runtime.state_notices id

let send_subagents runtime =
  let id = request_id runtime in
  Hashtbl.replace runtime.state_notices id "get_subagents";
  if not (send runtime (Tui_state.get_subagents_request ~id)) then
    Hashtbl.remove runtime.state_notices id

let send_todo runtime =
  let id = request_id runtime in
  Hashtbl.replace runtime.state_notices id "get_todo";
  if not (send runtime (Tui_state.get_state_request ~id)) then
    Hashtbl.remove runtime.state_notices id

let send_messages runtime =
  ignore (send runtime (Tui_state.get_messages_request ~id:(request_id runtime)))

let set_thinking runtime enabled =
  if runtime.state.show_thinking <> enabled then Tui_state.toggle_thinking runtime.state;
  runtime.needs_draw <- true

let report_theme runtime =
  Tui_state.add_notice runtime.state
    ("theme: " ^ Terminal_style.theme_name runtime.theme);
  runtime.needs_draw <- true

let set_theme runtime theme =
  runtime.theme <- theme;
  report_theme runtime

let open_connection options ~id =
  Rpc.open_connection_with_options ~session_dir:options.session_dir ~id
    ~provider_model:options.provider_model ~models_path:options.models_path
    ~profile:options.profile ~thinking:options.thinking

let close_selector runtime =
  runtime.selector <- None;
  runtime.entry_selector_title <- None;
  runtime.pending_entry_action <- None

let switch_now runtime target_id =
  match
    Tui_sessions.reconnect
      ~open_connection:(open_connection runtime.options)
      ~close_connection:Rpc.close_connection ~current:runtime.connection
      ~target_id
  with
  | Error error ->
    Tui_state.add_error runtime.state error;
    runtime.pending_switch <- None;
    runtime.needs_draw <- true
  | Ok (connection, id) ->
    Read_tracker.reset ~session_dir:runtime.options.session_dir
      ~id:runtime.state.session_id;
    Read_tracker.reset ~session_dir:runtime.options.session_dir ~id;
    runtime.connection <- connection;
    Hashtbl.clear runtime.submissions;
    Hashtbl.clear runtime.pending_rollbacks;
    Hashtbl.clear runtime.state_notices;
    runtime.images <- Tui_images.empty;
    runtime.last_submission <- "";
    Tui_state.reset_for_session runtime.state ~session_id:id;
    clear_history runtime;
    runtime.pending_switch <- None;
    runtime.pending_fork <- None;
    close_selector runtime;
    runtime.server_eof <- false;
    runtime.error_eof <- false;
    runtime.server_errors <- "";
    runtime.fatal_error <- None;
    runtime.cancel_requested <- false;
    runtime.quit_after_settlement <- false;
    runtime.scroll <- 0;
    runtime.follow_bottom <- true;
    Tui_state.add_session_notice runtime.state ("switched to session " ^ id);
    (match
       Tui_sessions.resume_sandbox_notices
         ~session_dir:runtime.options.session_dir ~id
     with
    | Ok notices -> List.iter (Tui_state.add_session_notice runtime.state) notices
    | Error error ->
        Tui_state.add_session_notice runtime.state
          ("warning: could not determine launch sandbox: " ^ error));
    runtime.needs_draw <- true;
    send_state runtime;
    send_messages runtime

let cancel_generation runtime =
  if runtime.state.active then (
    resolve_all_submissions runtime;
    runtime.cancel_requested <- true;
    runtime.state.pending_clear <- runtime.state.pending_clear + 1;
    let request = Tui_state.clear_queue_request ~id:(request_id runtime) in
    if not (send runtime request) then
      runtime.state.pending_clear <- max 0 (runtime.state.pending_clear - 1);
    (match Rpc.interrupt_connection runtime.connection with
     | Ok () -> ()
     | Error error -> Tui_state.add_error runtime.state error);
    if Tui_editor.text runtime.editor = "" && runtime.last_submission <> "" then (
      clear_history runtime;
      Tui_editor.set_text runtime.editor runtime.last_submission);
    runtime.needs_draw <- true)

let request_switch runtime target_id =
  if target_id = runtime.state.session_id then (
    close_selector runtime;
    Tui_state.add_notice runtime.state ("already in session " ^ target_id);
    runtime.needs_draw <- true)
  else
    match Tui_sessions.switch_plan ~active:runtime.state.active with
    | Immediate_switch -> switch_now runtime target_id
    | Switch_after_settlement ->
      runtime.pending_switch <- Some target_id;
      cancel_generation runtime

let request_new runtime =
  close_selector runtime;
  (match Tui_sessions.fresh_id runtime.options.session_dir with
   | Error error -> Tui_state.add_error runtime.state error
   | Ok id -> (
     match Tui_sessions.create ~session_dir:runtime.options.session_dir ~id with
     | Error error -> Tui_state.add_error runtime.state error
     | Ok () -> request_switch runtime id));
  runtime.needs_draw <- true

let open_resume runtime =
  (match Tui_sessions.list runtime.options.session_dir with
   | Error error -> Tui_state.add_error runtime.state error
   | Ok [] -> Tui_state.add_notice runtime.state "no sessions found"
   | Ok infos ->
     runtime.selector <-
       Some
         (Resume
            (Tui_sessions.selector ~current:runtime.state.session_id
               ~height:(max 1 (runtime.transcript_height - 1)) infos));
     runtime.pending_entry_action <- None;
     runtime.entry_selector_title <- None;
     Tui_state.add_notice runtime.state
       "resume selector: Up/Down or j/k choose, n new session, Right/Left expand/collapse, Enter reconnect, Esc cancel");
  runtime.needs_draw <- true

let default_entry_id runtime =
  match Store.read ~session_dir:runtime.options.session_dir ~id:runtime.state.session_id with
  | Error error -> Error error
  | Ok session ->
    (match Session.active_path session with
     | Error error -> Error error
     | Ok path ->
       (match List.find_map (fun entry -> entry.Session.id) (List.rev path) with
        | Some id -> Ok id
        | None -> Error "no active entry with an id to fork"))

let resolve_new_id runtime = function
  | Some id -> Ok id
  | None -> Tui_sessions.fresh_id runtime.options.session_dir

let execute_fork runtime entry_id new_id =
  let entry_result =
    match entry_id with
    | Some id -> Ok id
    | None -> default_entry_id runtime
  in
  match entry_result with
  | Error error -> Tui_state.add_error runtime.state error
  | Ok entry_id -> (
    match resolve_new_id runtime new_id with
    | Error error -> Tui_state.add_error runtime.state error
    | Ok new_id -> (
      match
        Store.fork ~session_dir:runtime.options.session_dir
          ~source_id:runtime.state.session_id ~entry_id ~new_id
      with
      | Ok _ -> request_switch runtime new_id
      | Error error -> Tui_state.add_error runtime.state error));
  runtime.needs_draw <- true

let open_entry_picker runtime ~action ~title =
  match
    Tui_entries.load ~session_dir:runtime.options.session_dir ~id:runtime.state.session_id
  with
  | Error error -> Tui_state.add_error runtime.state error
  | Ok [] -> Tui_state.add_notice runtime.state "no entries found"
  | Ok items ->
    runtime.selector <-
      Some
        (Entry
           (Tui_entries.selector
              ~height:(max 1 (runtime.transcript_height - 1)) items));
    runtime.pending_entry_action <- Some action;
    runtime.entry_selector_title <- Some title;
    runtime.needs_draw <- true

let request_fork runtime entry_id new_id =
  if runtime.state.active then (
    runtime.pending_fork <- Some (entry_id, new_id);
    cancel_generation runtime)
  else
    (match entry_id with
     | None ->
       open_entry_picker runtime ~action:`Fork
         ~title:"fork from entry (Up/Down or j/k, PageUp/PageDown, Right expand, Left collapse, Enter, Esc):"
     | Some _ -> execute_fork runtime entry_id new_id);
  runtime.needs_draw <- true

let send_rollback runtime target_id =
  let id = request_id runtime in
  if send runtime (Tui_state.rollback_request ~id ~target_id) then
    Hashtbl.replace runtime.pending_rollbacks id target_id;
  runtime.needs_draw <- true

let request_rollback runtime target_id =
  if runtime.state.active then
    Tui_state.add_error runtime.state "cannot roll back while a prompt is active"
  else
    (match target_id with
     | Some target_id -> send_rollback runtime target_id
     | None ->
       open_entry_picker runtime ~action:`Rollback
         ~title:"roll back to entry (Up/Down or j/k, PageUp/PageDown, Right expand, Left collapse, Enter, Esc):");
  runtime.needs_draw <- true

let request_quit runtime =
  if runtime.selector <> None then close_selector runtime
  else if runtime.state.active then (
    runtime.quit_after_settlement <- true;
    cancel_generation runtime)
  else runtime.quit <- true;
  runtime.needs_draw <- true

let force_quit runtime =
  if runtime.state.active then cancel_generation runtime;
  runtime.quit <- true;
  runtime.needs_draw <- true

let stage_images runtime paths =
  let result =
    match Project.of_env () with
    | Error error -> Error error
    | Ok (Some attachment) ->
      Tui_images.stage_at ~root:attachment.Project.directory runtime.images paths
    | Ok None -> Tui_images.stage runtime.images paths
  in
  match result with
  | Error error ->
    Tui_state.add_error runtime.state error;
    runtime.needs_draw <- true;
    Error error
  | Ok images ->
    runtime.images <- images;
    runtime.needs_draw <- true;
    Ok ()

let handle_command runtime line =
  (match Tui_state.parse_slash line with
  | State -> send_state ~notify:true runtime
  | Cost -> send_cost runtime
  | Subagents -> send_subagents runtime
  | Todo -> send_todo runtime
  | Messages -> send_messages runtime
  | Compact keep ->
    ignore
      (send runtime
         (Tui_state.compact_request ~id:(request_id runtime) ~keep_user_turns:keep))
  | Thinking enabled -> set_thinking runtime enabled
  | Wrap enabled ->
    runtime.state.wrap <- Option.value enabled ~default:(not runtime.state.wrap)
  | Theme None -> report_theme runtime
  | Theme (Some theme) -> set_theme runtime theme
  | Image_list -> Tui_state.add_notice runtime.state (Tui_images.list_text runtime.images)
  | Image_clear ->
    runtime.images <- Tui_images.clear;
    Tui_state.add_notice runtime.state "pending images cleared"
  | Image_add paths -> (
    match stage_images runtime paths with
    | Error _ -> ()
    | Ok () -> Tui_state.add_notice runtime.state (Tui_images.list_text runtime.images))
  | Scratchpad -> (
    match Memory_runtime.scratchpad_display ~root:(Memory_runtime.root ()) with
    | Ok text -> Tui_state.add_notice runtime.state text
    | Error error -> Tui_state.add_error runtime.state error)
  | New -> request_new runtime
  | Resume -> open_resume runtime
  | Fork (entry_id, new_id) -> request_fork runtime entry_id new_id
  | Rollback target_id -> request_rollback runtime target_id
  | Name None ->
    Tui_state.add_notice runtime.state
      (match runtime.state.session_name with
       | Some name -> "session name: " ^ name
       | None -> "session name: (unnamed)")
  | Name (Some name) ->
    ignore
      (send runtime
         (Tui_state.set_name_request ~id:(request_id runtime) ~name))
  | Help -> Tui_state.add_notice runtime.state help_text
  | Quit -> request_quit runtime
  | Invalid error -> Tui_state.add_error runtime.state error);
  runtime.needs_draw <- true

let submit runtime ~follow_up =
  let active = runtime.state.active in
  if follow_up && not active then ()
  else
    let text = Tui_editor.text runtime.editor in
    if String.trim text = "" then ()
    else if not (String.contains text '\n') && String.length text > 0 && text.[0] = '/' then (
      clear_history runtime;
      handle_command runtime text;
      Tui_editor.set_text runtime.editor "";
      runtime.needs_draw <- true)
    else
      let () = clear_history runtime in
      let id = request_id runtime in
      let kind =
        if not active then Prompt else if follow_up then Follow_up else Steer
      in
      let request =
        match kind with
        | Prompt ->
          Tui_state.prompt_request ~streaming_behavior:None ~id ~message:text
            ~images:runtime.images
        | Steer ->
          Tui_state.steer_request ~id ~message:text ~images:runtime.images
        | Follow_up ->
          Tui_state.follow_up_request ~id ~message:text ~images:runtime.images
      in
      let submission = { text; images = runtime.images } in
      if send runtime request then (
        Hashtbl.replace runtime.submissions id submission;
        runtime.last_submission <- text;
        if active then (
          if follow_up then Tui_state.note_follow_up_submission runtime.state
          else Tui_state.note_steer_submission runtime.state)
        else (
          runtime.state.active <- true;
          runtime.state.streaming <- true);
        runtime.images <- Tui_images.empty;
        Tui_editor.set_text runtime.editor "";
        runtime.needs_draw <- true)

let finish_transition runtime =
  if not runtime.state.active then (
    match runtime.pending_fork with
    | Some (entry_id, new_id) ->
      runtime.pending_fork <- None;
      execute_fork runtime entry_id new_id
    | None -> (
      match runtime.pending_switch with
      | Some target -> switch_now runtime target
      | None -> ()));
  if runtime.quit_after_settlement && not runtime.state.active then runtime.quit <- true

let refresh_state_requested record =
  match record with
  | `Assoc fields -> (
    match List.assoc_opt "type" fields with
    | Some (`String ("agent_settled" | "context_compacted" | "subagent_count")) ->
      true
    | Some (`String "response") -> (
      match List.assoc_opt "command" fields, List.assoc_opt "success" fields with
      | Some (`String ("compact" | "rollback")), Some (`Bool true) -> true
      | _ -> false)
    | _ -> false)
  | _ -> false

let handle_rollback_response runtime record =
  match record with
  | `Assoc fields -> (
    match
      List.assoc_opt "type" fields, List.assoc_opt "command" fields,
      List.assoc_opt "success" fields, List.assoc_opt "id" fields
    with
    | Some (`String "response"), Some (`String "rollback"), Some (`Bool success),
      Some (`String id) ->
      let target_id = Hashtbl.find_opt runtime.pending_rollbacks id in
      Hashtbl.remove runtime.pending_rollbacks id;
      if success then (
        Option.iter
          (fun target_id ->
            Tui_state.add_notice runtime.state ("rolled back to " ^ target_id))
          target_id;
        send_messages runtime)
    | _ -> ())
  | _ -> ()

let handle_rpc_record runtime record =
  let connection_before = runtime.connection in
  let refresh_state = refresh_state_requested record in
  let state_notice =
    match record with
    | `Assoc fields -> (
      match
        List.assoc_opt "type" fields, List.assoc_opt "command" fields,
        List.assoc_opt "id" fields, List.assoc_opt "success" fields
      with
      | Some (`String "response"), Some (`String command),
        Some (`String id), Some (`Bool true)
        when command = "get_state" || command = "get_cost"
             || command = "get_subagents" -> (
        match Hashtbl.find_opt runtime.state_notices id with
        | Some notice
          when notice = command
               || (notice = "get_todo" && command = "get_state") ->
          Hashtbl.remove runtime.state_notices id;
          Some
            (notice,
             match List.assoc_opt "data" fields with
             | Some data -> data
             | None -> `Null)
        | _ -> None)
      | Some (`String "response"), Some (`String command),
        Some (`String id), Some (`Bool false)
        when command = "get_state" || command = "get_cost"
             || command = "get_subagents" ->
        Hashtbl.remove runtime.state_notices id;
        None
      | _ -> None)
    | _ -> None
  in
  Tui_state.handle_record runtime.state record;
  handle_rollback_response runtime record;
  Terminal_title.set
    (Option.value runtime.state.session_name ~default:runtime.state.session_id);
  (match state_notice with
   | Some ("get_cost", data) ->
     Tui_state.add_notice runtime.state (State_report.cost_text data)
   | Some ("get_subagents", data) ->
     Tui_state.add_notice runtime.state (State_report.subagents_text data)
   | Some ("get_todo", data) ->
     Tui_state.add_notice runtime.state (State_report.todo_text data)
   | Some (_, data) -> Tui_state.add_notice runtime.state (State_report.text data)
   | None -> ());
  handle_submission_response runtime record;
  runtime.needs_draw <- true;
  let clear_queue_response =
    match record with
    | `Assoc fields -> (
      match
        List.assoc_opt "type" fields, List.assoc_opt "command" fields,
        List.assoc_opt "success" fields
      with
      | Some (`String "response"), Some (`String "clear_queue"),
        Some (`Bool true) -> true
      | _ -> false)
    | _ -> false
  in
  (if clear_queue_response then
     match runtime.state.queued_text with
     | Some text when text <> "" -> restore_editor_text runtime text
     | _ -> ());
  (match record with
   | `Assoc fields -> (
     match List.assoc_opt "type" fields with
     | Some (`String "agent_settled") ->
       resolve_all_submissions runtime;
       runtime.cancel_requested <- false;
       finish_transition runtime
     | Some (`String "response") -> (
       match List.assoc_opt "command" fields, List.assoc_opt "success" fields with
       | Some (`String "prompt"), Some (`Bool false) -> finish_transition runtime
       | _ -> ())
     | _ -> ())
   | _ -> ());
  if refresh_state && not runtime.quit && runtime.connection == connection_before then
    send_state runtime

let handle_rpc_line runtime line =
  match Yojson.Basic.from_string line with
  | exception Yojson.Json_error message ->
    Tui_state.add_error runtime.state ("invalid RPC response: " ^ message);
    runtime.needs_draw <- true
  | record -> handle_rpc_record runtime record

let rec read_rpc runtime =
  let connection = runtime.connection in
  let rec drain () =
    if runtime.connection != connection || runtime.quit then ()
    else
      match Rpc.read_line_nonblocking connection with
      | Error error ->
        runtime.fatal_error <- Some error;
        runtime.quit <- true
      | Ok `Would_block -> ()
      | Ok `Eof ->
        if not runtime.server_eof then (
          runtime.server_eof <- true;
          read_errors runtime;
          if not runtime.quit then
            runtime.fatal_error <- Some
              ("RPC server closed the connection"
               ^ if runtime.server_errors = "" then ""
                 else "\nRPC stderr: " ^ runtime.server_errors);
          runtime.quit <- true)
      | Ok (`Line line) ->
        handle_rpc_line runtime line;
        drain ()
  in
  drain ()

and read_errors runtime =
  let connection = runtime.connection in
  let rec drain () =
    if runtime.connection != connection || runtime.error_eof then ()
    else
      match Rpc.read_error_nonblocking connection with
      | Error error ->
        runtime.fatal_error <- Some error;
        runtime.quit <- true
      | Ok `Would_block -> ()
      | Ok `Eof -> runtime.error_eof <- true
      | Ok (`Data text) ->
        if String.length runtime.server_errors < 65536 then
          runtime.server_errors <- runtime.server_errors ^ text;
        drain ()
  in
  drain ()

let adjust_scroll runtime delta =
  runtime.scroll <- max 0 (runtime.scroll + delta);
  runtime.follow_bottom <- runtime.scroll = 0;
  runtime.needs_draw <- true

let select_entry runtime selector =
  let action = runtime.pending_entry_action in
  match Tui_entries.selected selector with
  | None -> close_selector runtime
  | Some item ->
    close_selector runtime;
    (match action with
     | Some `Fork -> execute_fork runtime (Some item.Tui_entries.id) None
     | Some `Rollback -> send_rollback runtime item.Tui_entries.id
     | None -> ());
    runtime.needs_draw <- true

let select_resume runtime =
  match runtime.selector with
  | Some (Resume selector) -> (
    match Tui_sessions.selected_row selector with
    | None -> close_selector runtime
    | Some { Tui_sessions.kind = Tui_sessions.Entry info; _ } ->
      close_selector runtime;
      request_switch runtime info.Tui_sessions.id
    | Some { Tui_sessions.kind = Tui_sessions.Unparented_group _; _ } ->
      runtime.selector <- Some (Resume (Tui_sessions.toggle selector)))
  | Some (Entry _) | None -> ()

let handle_selector_action runtime action =
  (* Vim-style navigation on the pager screens: plain j/k move the
     selection down/up. The remap is local to selector handling, so the
     editor still receives j/k as ordinary text when no selector is open. *)
  let action =
    match action with
    | Tui_keys.Insert uchar when Uchar.equal uchar (Uchar.of_char 'j') ->
      Tui_keys.Down
    | Tui_keys.Insert uchar when Uchar.equal uchar (Uchar.of_char 'k') ->
      Tui_keys.Up
    | _ -> action
  in
  match runtime.selector, action with
  | None, _ -> false
  | _, Tui_keys.Redraw -> false
  | Some selected_selector, _ -> (
    match selected_selector with
    | Resume selector -> (
    match action with
    | Tui_keys.Up ->
      runtime.selector <-
        Some
          (Resume
             (Tui_sessions.move ~height:selector.Tui_sessions.height (-1) selector))
    | Down ->
      runtime.selector <-
        Some
          (Resume
             (Tui_sessions.move ~height:selector.Tui_sessions.height 1 selector))
    | Tui_keys.Insert uchar when Uchar.equal uchar (Uchar.of_char 'n') ->
      request_new runtime
    | Page_up ->
      runtime.selector <-
        Some
          (Resume
             (Tui_sessions.move
                ~height:selector.Tui_sessions.height
                (-selector.Tui_sessions.height) selector))
    | Page_down ->
      runtime.selector <-
        Some
          (Resume
             (Tui_sessions.move ~height:selector.Tui_sessions.height
                selector.Tui_sessions.height selector))
    | Right -> runtime.selector <- Some (Resume (Tui_sessions.expand selector))
    | Left -> runtime.selector <- Some (Resume (Tui_sessions.collapse selector))
    | Submit -> select_resume runtime
    | Cancel -> close_selector runtime
    | Quit -> force_quit runtime
    | _ -> ())
    | Entry selector -> (
      match action with
      | Tui_keys.Up ->
        runtime.selector <-
          Some
            (Entry
               (Tui_entries.move ~height:selector.Tui_entries.height (-1) selector))
      | Down ->
        runtime.selector <-
          Some
            (Entry
               (Tui_entries.move ~height:selector.Tui_entries.height 1 selector))
      | Page_up ->
        runtime.selector <-
          Some
            (Entry
               (Tui_entries.move ~height:selector.Tui_entries.height
                  (-selector.Tui_entries.height) selector))
      | Page_down ->
        runtime.selector <-
          Some
            (Entry
               (Tui_entries.move ~height:selector.Tui_entries.height
                  selector.Tui_entries.height selector))
      | Right -> runtime.selector <- Some (Entry (Tui_entries.expand selector))
      | Left -> runtime.selector <- Some (Entry (Tui_entries.collapse selector))
      | Submit -> select_entry runtime selector
      | Cancel -> close_selector runtime
      | Quit -> force_quit runtime
      | _ -> ()));
    runtime.needs_draw <- true;
    true

let show_history_message runtime index messages draft =
  let text = List.nth messages index in
  Tui_editor.set_text runtime.editor text;
  runtime.history <- Some { index; draft; recalled = text }

let recall_previous runtime =
  sync_history runtime;
  let messages = List.rev (Tui_state.user_messages runtime.state) in
  if messages = [] then
    match runtime.history with
    | Some browse ->
      let draft = browse.draft in
      clear_history runtime;
      Tui_editor.set_text runtime.editor draft
    | None -> ()
  else
    match runtime.history with
    | None ->
      let draft = Tui_editor.text runtime.editor in
      show_history_message runtime 0 messages draft
    | Some browse ->
      let index = min (browse.index + 1) (List.length messages - 1) in
      show_history_message runtime index messages browse.draft

let recall_next runtime =
  sync_history runtime;
  match runtime.history with
  | None -> ()
  | Some browse when browse.index = 0 ->
    let draft = browse.draft in
    clear_history runtime;
    Tui_editor.set_text runtime.editor draft
  | Some browse ->
    let messages = List.rev (Tui_state.user_messages runtime.state) in
    if messages = [] then (
      let draft = browse.draft in
      clear_history runtime;
      Tui_editor.set_text runtime.editor draft)
    else
      let index =
        min (max 0 (browse.index - 1)) (List.length messages - 1)
      in
      show_history_message runtime index messages browse.draft

let handle_action runtime redraw action =
  if handle_selector_action runtime action then ()
  else (
    sync_history runtime;
    let editor = runtime.editor in
    let edits_editor =
      match action with
      | Submit when runtime.paste -> true
      | Insert _ | Insert_text _ | Newline | Backspace | Delete
      | Delete_word_left | Delete_word_right | Kill_next_line | Kill_prev_line
      | Yank | Undo ->
        true
      | _ -> false
    in
    if edits_editor then clear_history runtime;
    match action with
    | Insert uchar -> Tui_editor.insert editor uchar
    | Insert_text text -> Tui_editor.insert_text editor text
    | Newline -> Tui_editor.newline editor
    | Submit -> if runtime.paste then Tui_editor.newline editor else submit runtime ~follow_up:false
    | Follow_up -> if not runtime.paste then submit runtime ~follow_up:true
    | Backspace -> Tui_editor.backspace editor
    | Delete -> Tui_editor.delete editor
    | Delete_word_left -> Tui_editor.delete_word_left editor
    | Delete_word_right -> Tui_editor.delete_word_right editor
    | Left -> Tui_editor.left editor
    | Right -> Tui_editor.right editor
    | Word_left -> Tui_editor.word_left editor
    | Word_right -> Tui_editor.word_right editor
    | Up -> Tui_editor.up editor
    | Down -> Tui_editor.down editor
    | History_previous -> recall_previous runtime
    | History_next -> recall_next runtime
    | Home -> Tui_editor.home editor
    | End -> Tui_editor.end_ editor
    | Bot -> Tui_editor.bot editor
    | Eot -> Tui_editor.eot editor
    | Kill_next_line -> Tui_editor.kill_next_line editor
    | Kill_prev_line -> Tui_editor.kill_prev_line editor
    | Yank -> Tui_editor.yank editor
    | Undo -> Tui_editor.undo editor
    | Scroll_up -> adjust_scroll runtime 3
    | Scroll_down -> adjust_scroll runtime (-3)
    | Page_up -> adjust_scroll runtime (max 1 runtime.transcript_height)
    | Page_down -> adjust_scroll runtime (-max 1 runtime.transcript_height)
    | Toggle_thinking -> set_thinking runtime (not runtime.state.show_thinking)
    | Help -> Tui_state.add_notice runtime.state help_text
    | Quit -> force_quit runtime
    | Cancel ->
      if runtime.state.active then cancel_generation runtime
      else (
        clear_history runtime;
        Tui_editor.set_text editor "")
    | Redraw ->
      redraw ();
      send_state runtime
    | Paste_start -> runtime.paste <- true
    | Paste_end -> runtime.paste <- false
    | Ignore -> ());
    runtime.needs_draw <- true

(** [handle_actions runtime redraw actions] handles a drained burst of
    actions. While a bracketed paste is active and no selector is open,
    consecutive inserts and Enters accumulate into one [insert_text]
    call, so a paste does not touch the editor (or request a draw) per
    character. Every other action flushes the pending batch first, which
    preserves Enter-as-newline during a paste and normal submit outside
    one. The [redraw] callback is deferred: the event loop draws once,
    after the whole burst. *)
let handle_actions runtime redraw actions =
  let batch = Buffer.create 256 in
  let flush_batch () =
    if Buffer.length batch > 0 then (
      clear_history runtime;
      Tui_editor.insert_text runtime.editor (Buffer.contents batch);
      Buffer.clear batch;
      runtime.needs_draw <- true)
  in
  let rec loop = function
    | [] -> flush_batch ()
    | action :: rest ->
      if runtime.selector = None && runtime.paste then
        match action with
        | Tui_keys.Insert uchar ->
          Buffer.add_string batch
            (Zed_char.to_utf8 (Zed_char.unsafe_of_uChar uchar));
          loop rest
        | Tui_keys.Insert_text text -> Buffer.add_string batch text; loop rest
        | Tui_keys.Submit | Tui_keys.Newline -> Buffer.add_char batch '\n'; loop rest
        | _ ->
          flush_batch ();
          handle_action runtime redraw action;
          if runtime.quit then () else loop rest
      else (
        flush_batch ();
        handle_action runtime redraw action;
        if runtime.quit then () else loop rest)
  in
  loop actions

(** [drain_input runtime term] consumes the first terminal event plus every
    event Notty has already decoded, then handles the burst with
    [handle_actions]. Draining before the next draw coalesces redraws for
    a paste or key burst, and the pending check avoids waiting in
    [Unix.select] while decoded input is still queued. *)
let drain_input runtime term =
  let actions = ref [] in
  let saw_end = ref false in
  let rec collect first =
    if runtime.quit then ()
    else if first || Notty_unix.Term.pending term then
      match Notty_unix.Term.event term with
      | `Resize _ -> runtime.needs_draw <- true; collect false
      | `End -> saw_end := true
      | (`Key _ | `Mouse _ | `Paste _) as event ->
        actions := Tui_keys.of_event event :: !actions;
        collect false
  in
  collect true;
  (* Handle the whole decoded burst before applying End: setting quit
     first would make handle_actions stop after the first action and
     drop the rest of the burst. *)
  handle_actions runtime (fun () -> ()) (List.rev !actions);
  if !saw_end then (
    if not runtime.quit then runtime.fatal_error <- Some "terminal input closed";
    runtime.quit <- true)

let normalize_spinner_frame frame = ((frame mod 4) + 4) mod 4

let spinner_marker frame =
  [| "|"; "/"; "-"; "\\" |].(normalize_spinner_frame frame)

let spinner_interval = 0.12

let spinner_step ~now ~deadline ~active ~frame =
  if not active then 0, false, 0.0
  else if now >= deadline then
    normalize_spinner_frame (frame + 1), true, now +. spinner_interval
  else frame, false, deadline

let draw runtime term =
  let width, height = Notty_unix.Term.size term in
  let width = max 1 width in
  let height = max 1 height in
  let footer_height = if height < 5 then 0 else if height >= 6 then 3 else 2 in
  let desired_input_height =
    match runtime.selector with
    | Some _ -> 1
    | None ->
      Tui_view.editor_input_height ~wrap:runtime.state.wrap runtime.editor
        ~width ~height
  in
  let input_height =
    if height >= 3 then
      min desired_input_height (max 1 (height - footer_height - 1))
    else height
  in
  let transcript_height = max 0 (height - footer_height - input_height) in
  runtime.transcript_height <- transcript_height;
  (match runtime.selector with
   | Some (Resume selector) ->
     runtime.selector <-
       Some
         (Resume
            (Tui_sessions.move ~height:(max 1 (transcript_height - 1)) 0 selector))
   | Some (Entry selector) ->
     runtime.selector <-
       Some
         (Entry
            (Tui_entries.move ~height:(max 1 (transcript_height - 1)) 0 selector))
   | None -> ());
  let source_lines =
    match runtime.selector with
    | Some (Resume selector) ->
      Tui_view.selector_lines selector ~current_id:runtime.state.session_id ~width
    | Some (Entry selector) ->
      Tui_entries.selector_lines ?title:runtime.entry_selector_title selector ~width
    | None ->
      let spinner =
        if runtime.state.active then Some (spinner_marker runtime.spinner_frame)
        else None
      in
      let lines, cache =
        Tui_view.transcript_lines_cached ~cache:runtime.transcript_cache ?spinner
          runtime.state ~width
      in
      runtime.transcript_cache <- cache;
      lines
  in
  let total_lines = List.length source_lines in
  let requested_offset = if runtime.follow_bottom then 0 else runtime.scroll in
  let plan =
    Tui_view.plan_viewport ~total_lines ~height:transcript_height
      ~offset:requested_offset
      ~indicator:(if runtime.selector = None then Some "  ^ more above" else None)
  in
  if not runtime.follow_bottom then runtime.scroll <- plan.offset;
  let visible =
    Tui_view.viewport ?indicator:plan.indicator ~top:plan.top
      ~height:transcript_height source_lines
  in
  let input_lines, cursor =
    match runtime.selector with
    | Some (Resume _) ->
      ([[ { Tui_markdown.text = "Enter: reconnect  n: new  Esc: cancel";
            style = Tui_markdown.default_style } ]], None)
    | Some (Entry _) ->
      ([[ { Tui_markdown.text = "Enter: select  Esc: cancel";
            style = Tui_markdown.default_style } ]], None)
    | None ->
      Tui_view.editor_lines ~framed:true ~wrap:runtime.state.wrap runtime.editor
        ~width ~height:input_height
  in
  let footer =
    if footer_height = 0 then []
    else
      Tui_view.footer_lines ~separator:(footer_height = 3) runtime.state
        ~image_count:(Tui_images.count runtime.images) ~width
  in
  let image_width = width in
  let image =
    Tui_view.lines_image ~color:runtime.color ~theme:runtime.theme ~width visible
    |> fun transcript ->
    Notty.I.(transcript <-> Tui_view.lines_image ~color:runtime.color ~theme:runtime.theme ~width:image_width input_lines <-> Tui_view.lines_image ~color:runtime.color ~theme:runtime.theme ~width:image_width footer)
  in
  let image =
    let missing = max 0 (height - Notty.I.height image) in
    Notty.I.(image <-> Notty.I.void image_width missing)
  in
  let image =
    let excess = max 0 (Notty.I.height image - height) in
    if excess = 0 then image else Notty.I.vcrop 0 excess image
  in
  Notty_unix.Term.image term image;
  let cursor =
    match cursor with
    | Some (x, y) when runtime.selector = None -> Some (x, transcript_height + y)
    | _ -> None
  in
  Notty_unix.Term.cursor term cursor;
  runtime.needs_draw <- false

let event_loop runtime term stop_requested =
  let rec loop () =
    if runtime.quit || !stop_requested then ()
    else (
      if runtime.needs_draw then draw runtime term;
      let input_fd, _ = Notty_unix.Term.fds term in
      let polled_connection = runtime.connection in
      let output_fd = Rpc.output_fd polled_connection in
      let error_fd = Rpc.error_fd polled_connection in
      let descriptors =
        input_fd :: output_fd :: (if runtime.error_eof then [] else [ error_fd ])
      in
      let before_select = Unix.gettimeofday () in
      let wait =
        if runtime.state.active then
          max 0.01 (min 0.2 (runtime.spinner_deadline -. before_select))
        else 0.2
      in
      let ready =
        try
          let ready, _, _ = Unix.select descriptors [] [] wait in
          ready
        with
        | Unix.Unix_error (Unix.EINTR, _, _) -> []
        | exn ->
          runtime.fatal_error <- Some (Printexc.to_string exn);
          runtime.quit <- true;
          []
      in
      if not runtime.quit && not !stop_requested then (
        if List.mem output_fd ready then read_rpc runtime;
        if not runtime.error_eof && List.mem error_fd ready
           && runtime.connection == polled_connection
        then read_errors runtime;
        if not runtime.quit
           && (Notty_unix.Term.pending term || List.mem input_fd ready)
        then drain_input runtime term;
        let now = Unix.gettimeofday () in
        let next_frame, redraw, deadline =
          spinner_step ~now ~deadline:runtime.spinner_deadline
            ~active:runtime.state.active ~frame:runtime.spinner_frame
        in
        runtime.spinner_frame <- next_frame;
        runtime.spinner_deadline <- deadline;
        if redraw then runtime.needs_draw <- true;
        loop ()))
  in
  loop ()

let install_signals stop_requested =
  List.map
    (fun signal ->
      let previous =
        Sys.signal signal (Sys.Signal_handle (fun _ -> stop_requested := true))
      in
      signal, previous)
    [ Sys.sigint; Sys.sigterm; Sys.sighup ]

let restore_signals handlers = List.iter (fun (signal, previous) -> Sys.set_signal signal previous) handlers

let is_tty fd = try Unix.isatty fd with _ -> false

let require_tty () =
  if is_tty Unix.stdin && is_tty Unix.stdout then Ok ()
  else Error "tui requires a TTY on stdin and stdout"

let run options =
  match require_tty () with
  | Error error -> Error error
  | Ok () -> (
    match Sys.getenv_opt "TERM" with
    | None | Some "" | Some "dumb" -> Error "tui requires TERM to name an ANSI terminal"
    | Some _ -> (
      match open_connection options ~id:options.id with
      | Error error -> Error error
      | Ok connection ->
        let stop_requested = ref false in
        let handlers = install_signals stop_requested in
        let runtime = create_runtime options connection in
        if options.resume then open_resume runtime;
        let term =
          try Some (Notty_unix.Term.create ~dispose:false ~nosig:true ~mouse:false ~bpaste:true ())
          with _ -> None
        in
        (match term with
         | None ->
           restore_signals handlers;
           ignore (Rpc.close_connection connection);
           Error "could not initialize the full-screen terminal"
         | Some term ->
           Terminal_title.set options.id;
           let result =
             try
               send_state runtime;
               send_messages runtime;
               event_loop runtime term stop_requested;
               match runtime.fatal_error with
               | Some error -> Error error
               | None -> Ok ()
             with exn -> Error (Printexc.to_string exn)
           in
           (try Notty_unix.Term.release term with _ -> ());
           Terminal_title.reset ();
           if runtime.state.active then ignore (Rpc.interrupt_connection runtime.connection);
           let close_result =
             try Rpc.close_connection runtime.connection with
             | exn -> Error (Printexc.to_string exn)
           in
           restore_signals handlers;
           (match result, close_result with
            | Error error, _ -> Error error
            | Ok (), Error error -> Error error
            | Ok (), Ok () -> Ok ()))))
