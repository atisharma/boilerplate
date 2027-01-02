let ( let* ) = Result.bind

let default_timeout_seconds = 600
let default_max_turns = 250

let random_state = Random.State.make_self_init ()

let schema_name schema =
  match Util.field "function" schema with
  | Some function_json -> Util.string_field "name" function_json
  | None -> None

let prepare_capability ~depth ~max_depth ~tools
    (capability : Agent_loop.tool_capability) =
  let* () = Subagent_depth.validate_allowlist ~depth ~max_depth ~tools in
  let available = List.filter_map schema_name capability.Agent_loop.schemas in
  match List.find_opt (fun name -> not (List.mem name available)) tools with
  | Some name -> Error ("unknown subagent tool: " ^ name)
  | None ->
    let schemas =
      List.filter
        (fun schema ->
          match schema_name schema with
          | Some name -> List.mem name tools
          | None -> false)
        capability.Agent_loop.schemas
    in
    let execute_detailed ~store ~provider_model ~models_path ~session_dir ~id ~call =
      if List.mem call.Model.name tools then
        capability.Agent_loop.execute_detailed ~store ~provider_model ~models_path
          ~session_dir ~id ~call
      else Error ("subagent tool is not allowed: " ^ call.Model.name)
    in
    Ok
      ({ Agent_loop.schemas = schemas; execute_detailed;
         output_text = capability.Agent_loop.output_text }
        : Agent_loop.tool_capability)

type child_spec = {
  id : string;
  parent_id : string;
  depth : int;
  lineage : string list;
  resume_from : string option;
}

type child_process = {
  spec : child_spec;
  pid : int;
  result_path : string;
  error_path : string;
  untrack : unit -> unit;
}

type child_result = { spec : child_spec; reply : string }

type child_status = Running | Completed | Failed | Timed_out | Cancelled

type progress = {
  mutable status : child_status;
  mutable phase : string;
  mutable last_text : string;
  mutable last_tool : string option;
  mutable last_tool_summary : string option;
  mutable tool_count : int;
  mutable updated : float;
  mutable result_preview : string option;
  mutable error : string option;
}

type tracked_child = {
  child : child_process;
  role : string option;
  session_dir : string;
  control_dir : string;
  started_at : float;
  deadline : float;
  timeout_seconds : int;
  mutable watcher : Thread.t option;
  mutable cancel_requested : bool;
  mutable cancel_reason : string option;
  mutable ended_at : float option;
  progress : progress;
  mutable next_steer : int;
}

let registry_lock = ref (Mutex.create ())
let tracked_children = ref []
let registry_closing = ref false
let active_children = Atomic.make 0
let active_count () = Atomic.get active_children
let active_count_listener = ref (fun _ -> ())
let active_count_lock = ref (Mutex.create ())
let set_active_count_listener listener = active_count_listener := listener

let adjust_active_count delta =
  let lock = !active_count_lock in
  Mutex.lock lock;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock lock)
    (fun () ->
      ignore (Atomic.fetch_and_add active_children delta);
      let count = active_count () in
      !active_count_listener count;
      count)

let max_tracked_children = 16
let max_progress_bytes = 16 * 1024
let max_stdout_bytes = 16 * 1024
let max_last_text_bytes = 2 * 1024
let max_preview_bytes = 2 * 1024
let max_tool_summary_bytes = 512
let max_steer_bytes = 4 * 1024
let max_steer_queue = 32

let with_registry f =
  let lock = !registry_lock in
  Mutex.lock lock;
  Fun.protect ~finally:(fun () -> Mutex.unlock lock) f

let reset_inherited_registry () =
  registry_lock := Mutex.create ();
  active_count_lock := Mutex.create ();
  active_count_listener := (fun _ -> ());
  tracked_children := [];
  registry_closing := false;
  Atomic.set active_children 0

let status_name = function
  | Running -> "running"
  | Completed -> "completed"
  | Failed -> "failed"
  | Timed_out -> "timed_out"
  | Cancelled -> "cancelled"

let remove path = try Sys.remove path with Sys_error _ -> ()

let rec remove_tree path =
  try
    if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
      Array.iter
        (fun name -> remove_tree (Filename.concat path name))
        (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path
  with Unix.Unix_error _ | Sys_error _ -> ()

let truncate_text ~max_bytes text =
  let marker = "...[truncated]" in
  if String.length text <= max_bytes then text
  else if max_bytes <= String.length marker then String.sub marker 0 max_bytes
  else
    let length = max_bytes - String.length marker in
    let rec utf8_boundary index =
      if index <= 0 then 0
      else
        let code = Char.code text.[index] in
        if code land 0xc0 = 0x80 then utf8_boundary (index - 1) else index
    in
    let length = utf8_boundary length in
    String.sub text 0 length ^ marker

let read_prefix ~max_bytes path =
  try
    let channel = open_in_bin path in
    Ok
      (Fun.protect
         ~finally:(fun () -> close_in channel)
         (fun () ->
           let length = in_channel_length channel in
           let amount = min length (max_bytes + 1) in
           let text = really_input_string channel amount in
           if length > max_bytes then truncate_text ~max_bytes text else text))
  with
  | Sys_error message -> Error message
  | End_of_file -> Error "unexpected end of file"

let write_atomic path directory contents =
  try
    let temp = Filename.temp_file ~temp_dir:directory ".subagent-control" ".tmp" in
    let result =
      match Util.write_text ~chmod:0o600 temp contents with
      | Error error -> Error error
      | Ok () -> (
        try Unix.rename temp path; Ok () with
        | Unix.Unix_error (error, _, _) ->
          Error (Unix.error_message error))
    in
    (match result with Error _ -> remove temp | Ok () -> ());
    result
  with
  | Sys_error message -> Error message
  | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

let new_progress () =
  { status = Running; phase = "starting"; last_text = "";
    last_tool = None; last_tool_summary = None; tool_count = 0;
    updated = Unix.gettimeofday (); result_preview = None; error = None }

let option_string value = match value with Some value -> `String value | None -> `Null

let progress_json id progress =
  let id = truncate_text ~max_bytes:256 id in
  `Assoc
    ["id", `String id; "sessionId", `String id;
     "status", `String (status_name progress.status);
     "phase", `String (truncate_text ~max_bytes:128 progress.phase);
     "lastText", `String (truncate_text ~max_bytes:max_last_text_bytes progress.last_text);
     "progress", `String (truncate_text ~max_bytes:max_last_text_bytes progress.last_text);
     "lastTool",
     option_string
       (Option.map (truncate_text ~max_bytes:128) progress.last_tool);
     "lastToolSummary",
     option_string
       (Option.map (truncate_text ~max_bytes:max_tool_summary_bytes)
          progress.last_tool_summary);
     "toolCount", `Int progress.tool_count;
     "updated", `Float progress.updated;
     "resultPreview",
     option_string
       (Option.map (truncate_text ~max_bytes:max_preview_bytes)
          progress.result_preview);
     "error",
     option_string
       (Option.map (truncate_text ~max_bytes:max_preview_bytes) progress.error)]

let write_progress control_dir id progress =
  let path = Filename.concat control_dir "progress.json" in
  write_atomic path control_dir (Yojson.Basic.to_string (progress_json id progress))

let process_exists pid =
  try Unix.kill pid 0; true with
  | Unix.Unix_error (Unix.ESRCH, _, _) -> false
  | Unix.Unix_error _ -> true

let process_is_live pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  let stat =
    try
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in channel)
        (fun () -> Some (input_line channel))
    with Sys_error _ | End_of_file -> None
  in
  match stat with
  | None -> process_exists pid
  | Some stat -> (
    match String.rindex_opt stat ')' with
    | None -> true
    | Some close ->
      let rest =
        String.sub stat (close + 1) (String.length stat - close - 1)
        |> String.trim
      in
      rest = "" || not (List.mem rest.[0] [ 'Z'; 'X'; 'x' ]))

let steering_directory control_dir = Filename.concat control_dir "steering"
let steering_lock_path control_dir = Filename.concat control_dir "steering.lock"
let steering_closed_path control_dir = Filename.concat control_dir "steering.closed"

let stale_steering_lock path =
  match Util.read_text ~max_bytes:64 path with
  | Error _ -> false
  | Ok text -> (
    match int_of_string_opt (String.trim text) with
    | Some pid when pid > 0 -> not (process_is_live pid)
    | _ -> false)

let sleep_seconds seconds =
  try ignore (Unix.select [] [] [] seconds) with Unix.Unix_error _ -> ()

let rec acquire_steering_lock control_dir attempts =
  if attempts = 0 then Error "timed out waiting for subagent steering lock"
  else
    let path = steering_lock_path control_dir in
    try
      let fd =
        Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL] 0o600
      in
      Unix.close fd;
      (match Util.write_text path (string_of_int (Unix.getpid ())) with
       | Ok () -> Ok ()
       | Error error -> remove path; Error error)
    with
    | Unix.Unix_error (Unix.EEXIST, _, _) ->
      if stale_steering_lock path then remove path;
      sleep_seconds 0.01;
      acquire_steering_lock control_dir (attempts - 1)
    | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
    | Sys_error message -> Error message

let with_steering_lock control_dir f =
  match acquire_steering_lock control_dir 200 with
  | Error error -> Error error
  | Ok () ->
    Fun.protect
      ~finally:(fun () -> remove (steering_lock_path control_dir))
      f

let steering_names control_dir prefix =
  try
    Sys.readdir (steering_directory control_dir)
    |> Array.to_list
    |> List.filter (fun name -> String.starts_with ~prefix name)
    |> List.sort String.compare
  with Sys_error _ -> []

let pending_steer_count control_dir =
  List.length (steering_names control_dir "message-")
  + List.length (steering_names control_dir ".claim-")

let claim_steering control_dir name =
  let directory = steering_directory control_dir in
  let source = Filename.concat directory name in
  let claimed =
    Filename.concat directory
      (Printf.sprintf ".claim-%d-%s" (Unix.getpid ()) name)
  in
  try Unix.rename source claimed; Some claimed with Unix.Unix_error _ -> None

let drain_steering control_dir ~final_turn ~append =
  with_steering_lock control_dir (fun () ->
      if final_turn then (
        if not (Sys.file_exists (steering_closed_path control_dir)) then
          ignore
            (write_atomic (steering_closed_path control_dir) control_dir "closed");
        Ok (pending_steer_count control_dir > 0))
      else if Sys.file_exists (steering_closed_path control_dir) then Ok false
      else
        let names = steering_names control_dir "message-" in
        let rec deliver delivered = function
          | [] -> Ok delivered
          | name :: rest -> (
            match claim_steering control_dir name with
            | None -> deliver delivered rest
            | Some claimed -> (
              match read_prefix ~max_bytes:max_steer_bytes claimed with
              | Error error ->
                remove claimed;
                Error error
              | Ok message -> (
                match append (`String ("Parent steering: " ^ message)) with
                | Error error ->
                  remove claimed;
                  Error error
                | Ok () ->
                  remove claimed;
                  deliver true rest)))
        in
        deliver false names)

let empty_output_text output =
  let parts =
    [output.Tool.stdout; output.Tool.stderr]
    |> List.filter (fun part -> part <> "")
  in
  let text = String.concat "\n" parts in
  if output.Tool.exit_code = 0 then text
  else if text = "" then Printf.sprintf "[exit %d]" output.Tool.exit_code
  else text ^ Printf.sprintf "\n[exit %d]" output.Tool.exit_code

let empty_tool_capability =
  { Agent_loop.schemas = [];
    execute_detailed =
      (fun ~store:_ ~provider_model:_ ~models_path:_ ~session_dir:_ ~id:_ ~call:_ ->
        Error "subagent tool is not allowed");
    output_text = empty_output_text }

let append_role_prompt role role_prompt system_prompt =
  match role, role_prompt with
  | Some name, Some prompt ->
    system_prompt ^ "\n\n## Subagent role: " ^ name ^ "\n\n" ^ prompt
  | _ -> system_prompt

let complete_interrupted_tool_calls ~session_dir ~id =
  let store = Store.jsonl ~session_dir in
  let* session = store.Store.read ~id in
  let* messages = Context.messages session in
  let completed =
    List.fold_left
      (fun ids message ->
        match message.Context.tool_call_id with
        | Some call_id -> call_id :: ids
        | None -> ids)
      [] messages
  in
  let missing, _ =
    List.fold_left
      (fun (acc, seen) message ->
        if message.Context.role <> "assistant" then (acc, seen)
        else
          List.fold_left
            (fun (acc, seen) call ->
              match Util.field "id" call, Util.field "name" call with
              | Some (`String call_id), Some (`String tool_name)
                when not (List.mem call_id seen) ->
                (call_id, tool_name) :: acc, call_id :: seen
              | _ -> acc, seen)
            (acc, seen) message.Context.tool_calls)
      ([], completed) messages
  in
  let rec append = function
    | [] -> Ok ()
    | (tool_call_id, tool_name) :: rest ->
      let* _ =
        store.Store.append_tool_result_unlocked ~id ~tool_call_id ~tool_name
          ~text:"The previous subagent session ended before this tool call completed."
          ~is_error:true
      in
      append rest
  in
  append (List.rev missing)

let validate_resume_source ~session_dir ~parent_id = function
  | None -> Ok ()
  | Some resume_from ->
    Store.validate_resume_subagent ~session_dir ~parent_id ~resume_from

let create_child_session ~session_dir ~id ~parent_id ~depth ~role ~tools ~profile
    ~thinking ~resume_from =
  let subagent_config : Session.subagent_config =
    { agent = role; allowed_tools = Some tools; profile; thinking }
  in
  match resume_from with
  | None ->
    Store.create_subagent_with_config ~session_dir ~id ~cwd:(Sys.getcwd ())
      ~parent_id ~depth ~subagent_config
  | Some resume_from ->
    let* path =
      Store.resume_subagent_with_config ~session_dir ~id ~cwd:(Sys.getcwd ())
        ~parent_id ~depth ~resume_from ~subagent_config
    in
    Result.map (fun () -> path)
      (complete_interrupted_tool_calls ~session_dir ~id)

(* Hold the child run lock from session creation through completion. *)
let with_child_run_lock ~session_dir ~id ~on_error f =
  let invoked = ref false in
  match Store.with_run_lock ~session_dir ~id (fun () ->
      invoked := true;
      f ();
      Ok ()) with
  | Error error -> on_error error
  | Ok () when !invoked -> ()
  | Ok () -> on_error "child run lock did not invoke callback"

let run_child_with_lock ~session_dir ~id ~parent_id ~depth ~role ~tools ~profile
    ~thinking ~resume_from ~on_error f =
  match Store.ensure_session_dir ~session_dir with
  | Error error -> on_error error
  | Ok () ->
    with_child_run_lock ~session_dir ~id ~on_error (fun () ->
        match
          create_child_session ~session_dir ~id ~parent_id ~depth ~role ~tools ~profile
            ~thinking ~resume_from
        with
        | Error error -> on_error error
        | Ok _ -> f ())

(* The agent loop must not acquire the child run lock a second time. *)
let child_store_with_run_lock_held ~session_dir =
  let store = Store.jsonl ~session_dir in
  { store with Store.with_run_lock = fun ~id:_ f -> f () }

let background_child_main session_dir id provider_model models_path ~profile
    ~thinking ~role ~role_prompt prompt result_path error_path ~tools ~tool_capability
    ~max_turns ~parent_id ~child_depth ~child_lineage ~resume_from ~control_dir =
  let progress = new_progress () in
  let text = ref "" in
  let text_full = ref false in
  let last_write = ref 0.0 in
  let marker = "...[truncated]" in
  let flush ~force =
    let now = Unix.gettimeofday () in
    if force || now -. !last_write >= 0.1 then (
      last_write := now;
      progress.updated <- now;
      progress.last_text <-
        (if !text_full then !text ^ marker else !text);
      ignore (write_progress control_dir id progress))
  in
  let append_text delta =
    if not !text_full && delta <> "" then (
      let combined = !text ^ delta in
      if String.length combined <= max_last_text_bytes then text := combined
      else (
        let keep = max_last_text_bytes - String.length marker in
        text := String.sub combined 0 keep;
        text_full := true));
    progress.phase <- "model";
    flush ~force:false
  in
  let on_tool_result (_call_id, name, _details, summary) =
    progress.phase <- "tool";
    progress.tool_count <- progress.tool_count + 1;
    progress.last_tool <- Some name;
    progress.last_tool_summary <- summary;
    flush ~force:true
  in
  let finish result =
    let path, text_value, code, status, phase =
      match result with
      | Ok reply -> result_path, reply, 0, Completed, "completed"
      | Error error -> error_path, error, 1, Failed, "failed"
    in
    progress.status <- status;
    progress.phase <- phase;
    progress.updated <- Unix.gettimeofday ();
    (match result with
     | Ok reply ->
       progress.last_text <- truncate_text ~max_bytes:max_last_text_bytes reply;
       progress.result_preview <-
         Some (truncate_text ~max_bytes:max_preview_bytes reply)
     | Error error ->
       progress.error <- Some (truncate_text ~max_bytes:max_preview_bytes error));
    ignore (write_progress control_dir id progress);
    (* The durable session retains the full reply; control files hold only a
       bounded preview for status and diagnostics. *)
    match Util.write_text path (truncate_text ~max_bytes:max_preview_bytes text_value) with
    | Ok () -> exit code
    | Error write_error ->
      let message =
        Printf.sprintf "subagent could not write child %s: %s"
          (if code = 0 then "result" else "error") write_error
      in
      progress.status <- Failed;
      progress.phase <- "failed";
      progress.error <- Some message;
      progress.updated <- Unix.gettimeofday ();
      ignore (write_progress control_dir id progress);
      let _ = Util.write_text error_path message in
      exit 1
  in
  try
    Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" (string_of_int child_depth);
    Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE"
      (String.concat "," child_lineage);
    run_child_with_lock ~session_dir ~id ~parent_id ~depth:child_depth ~role ~tools
      ~profile ~thinking ~resume_from ~on_error:(fun error -> finish (Error error))
      (fun () ->
      match Model.load_selected_capability ?profile ?thinking ~path:models_path
              ~provider_model ()
      with
      | Error error -> finish (Error error)
      | Ok loaded -> (
        match Prompt_runtime.load ~session_dir () with
        | Error error -> finish (Error error)
        | Ok base_system_prompt ->
          let system_prompt = append_role_prompt role role_prompt base_system_prompt in
          let store = child_store_with_run_lock_held ~session_dir in
          let metadata = loaded.Model.effective.metadata in
          let capability =
            match tool_capability with
            | Some capability -> capability
            | None -> empty_tool_capability
          in
          let drain_queues ~include_follow_up:_ ~final_turn ~append () =
            drain_steering control_dir ~final_turn ~append
          in
          progress.phase <- "model";
          progress.updated <- Unix.gettimeofday ();
          ignore (write_progress control_dir id progress);
          (match
             Agent_loop.run_tools_with_thinking_and_compaction_callbacks_content_and_queue_drain
               ~drain_queues ~on_thinking_delta:(fun _ -> ())
               ~on_context_compacted:(fun _ -> ()) ~system_prompt
               ~metadata:(Some metadata) ~model:loaded.Model.capability ~store
               ~tools:capability ~provider_model ~models_path ~on_text_delta:append_text
               ~on_tool_result ~on_tool_call:(fun _ -> ()) ~id ~prompt_content:(`String prompt) ~max_turns
           with
           | Error error -> finish (Error error)
           | Ok run -> (
             match run.Agent_loop.error with
             | Some error -> finish (Error error)
             | None -> (
               match run.Agent_loop.reply with
               | Some reply -> finish (Ok reply)
               | None -> finish (Error "subagent tool loop ended without a reply"))))))
  with exn -> finish (Error (Printexc.to_string exn))

let child_main session_dir id provider_model models_path ~profile ~thinking ~role
    ~role_prompt prompt result_path error_path ~tools ~tool_capability ~max_turns
    ~parent_id ~child_depth ~child_lineage ~resume_from =
  let finish result =
    let path, text, status =
      match result with
      | Ok reply -> result_path, reply, 0
      | Error error -> error_path, error, 1
    in
    match Util.write_text path text with
    | Ok () -> exit status
    | Error write_error ->
      let label = if status = 0 then "result" else "error" in
      let message =
        Printf.sprintf "subagent could not write child %s: %s" label write_error
      in
      let _ = Util.write_text error_path message in
      exit 1
  in
  try
    Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" (string_of_int child_depth);
    Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE"
      (String.concat "," child_lineage);
    run_child_with_lock ~session_dir ~id ~parent_id ~depth:child_depth ~role ~tools
      ~profile ~thinking ~resume_from ~on_error:(fun error -> finish (Error error))
      (fun () ->
      match Model.load_selected_capability ?profile ?thinking ~path:models_path
              ~provider_model ()
      with
      | Error error -> finish (Error error)
      | Ok loaded -> (
        match Prompt_runtime.load ~session_dir () with
        | Error error -> finish (Error error)
        | Ok base_system_prompt ->
          let system_prompt = append_role_prompt role role_prompt base_system_prompt in
          let store = child_store_with_run_lock_held ~session_dir in
          let metadata = loaded.Model.effective.metadata in
          match tools, tool_capability with
          | [], _ -> (
            match
              Agent_loop.run_chat_with_system_prompt_and_metadata ~system_prompt ~metadata
                ~model:loaded.Model.capability ~store ~id ~prompt
            with
            | Ok reply -> finish (Ok reply)
            | Error error -> finish (Error error))
          | _ :: _, Some tools_capability -> (
            match max_turns with
            | None -> finish (Error "subagent tool turn limit is missing")
            | Some max_turns ->
              match
                Agent_loop.run_tools_with_system_prompt_and_metadata ~system_prompt
                  ~metadata:(Some metadata) ~model:loaded.Model.capability ~store
                  ~tools:tools_capability ~provider_model ~models_path
                  ~on_text_delta:(fun _ -> ()) ~on_tool_result:(fun _ -> ()) ~id ~prompt
                  ~max_turns
              with
              | Error error -> finish (Error error)
              | Ok run -> (
                match run.Agent_loop.error with
                | Some error -> finish (Error error)
                | None -> (
                  match run.Agent_loop.reply with
                  | Some reply -> finish (Ok reply)
                  | None -> finish (Error "subagent tool loop ended without a reply"))))
          | _ :: _, None -> finish (Error "subagent tools require a tool capability")))
  with exn -> finish (Error (Printexc.to_string exn))

let terminate_process_tree pid =
  Cancel.terminate_process_tree ~group_fallback:true pid

let rec reap_child pid =
  try ignore (Unix.waitpid [] pid) with
  | Unix.Unix_error (Unix.EINTR, _, _) -> reap_child pid

let rec wait_child ~session_id pid deadline =
  try
    if Unix.gettimeofday () >= deadline then (
      terminate_process_tree pid;
      reap_child pid;
      Error
        (Printf.sprintf
           "subagent timed out: sessionId=%s. Resume with action \"resume\" and id \"%s\" to continue from this session's transcript, or retry with a longer timeout_seconds."
           session_id session_id))
    else
      let waited, status = Unix.waitpid [Unix.WNOHANG] pid in
      if waited = 0 then (
        (try ignore (Unix.select [] [] [] 0.05) with Unix.Unix_error _ -> ());
        wait_child ~session_id pid deadline)
      else
        match status with
        | Unix.WEXITED 0 -> Ok ()
        | Unix.WEXITED code ->
          Error (Printf.sprintf "subagent exited with status %d" code)
        | Unix.WSIGNALED signal ->
          Error (Printf.sprintf "subagent killed by signal %d" signal)
        | Unix.WSTOPPED signal ->
          Error (Printf.sprintf "subagent stopped by signal %d" signal)
  with Unix.Unix_error (Unix.EINTR, _, _) -> wait_child ~session_id pid deadline

let prepare_child ?resume_from parent_id index ~depth ~lineage =
  let id =
    Printf.sprintf "%s-sub-%d-%06x" parent_id index (Random.State.int random_state 0x1000000)
  in
  match Subagent_depth.child_context ~parent_id ~child_id:id ~depth ~lineage with
  | Error error -> Error error
  | Ok (child_depth, child_lineage) ->
    Ok { id; parent_id; depth = child_depth; lineage = child_lineage; resume_from }

let rec prepare_background_child ?resume_from session_dir parent_id index ~depth ~lineage attempts =
  if attempts = 0 then Error "could not allocate a unique subagent child id"
  else
    let id =
      Printf.sprintf "sub-%d-%06x-%d-%06x" (Unix.getpid ())
        (Hashtbl.hash parent_id land 0xffffff) index
        (Random.State.int random_state 0x1000000)
    in
    if id = parent_id || List.mem id lineage
       || Sys.file_exists (Store.session_path session_dir id)
       || Sys.file_exists (Store.workspace_path session_dir id)
    then prepare_background_child ?resume_from session_dir parent_id index ~depth ~lineage
         (attempts - 1)
    else
      match Subagent_depth.child_context ~parent_id ~child_id:id ~depth ~lineage with
      | Error error -> Error error
      | Ok (child_depth, child_lineage) ->
        Ok { id; parent_id; depth = child_depth; lineage = child_lineage; resume_from }

let spawn_child session_dir provider_model models_path ~profile ~thinking ~role
    ~role_prompt spec prompt ~tools ~tool_capability ~max_turns ?control_dir () =
  let result_path = ref None in
  let error_path = ref None in
  let in_child = ref false in
  try
    (match control_dir with
     | Some directory ->
       result_path := Some (Filename.concat directory "result.txt");
       error_path := Some (Filename.concat directory "error.txt")
     | None ->
       let path = Filename.temp_file "boilerplate-subagent-result" ".txt" in
       result_path := Some path;
       let path = Filename.temp_file "boilerplate-subagent-error" ".txt" in
       error_path := Some path);
    let pid = Unix.fork () in
    if pid = 0 then (
      in_child := true;
      List.iter
        (fun fd ->
          let null_fd = Unix.openfile "/dev/null" [Unix.O_RDWR] 0 in
          Unix.dup2 null_fd fd;
          if null_fd <> fd then Unix.close null_fd)
        [Unix.stdin; Unix.stdout; Unix.stderr];
      Cancel.clear_active ();
      Store.reset_locks_after_fork ();
      Read_tracker.reset_after_fork ();
      reset_inherited_registry ();
      (try ignore (Unix.setsid ()) with Unix.Unix_error _ -> ());
      (try Sys.set_signal Sys.sigint Sys.Signal_default with _ -> ());
      (match control_dir with
      | Some directory ->
        background_child_main session_dir spec.id provider_model models_path
          ~profile ~thinking ~role ~role_prompt prompt (Option.get !result_path)
          (Option.get !error_path) ~tools ~tool_capability
          ~max_turns:(Option.get max_turns) ~parent_id:spec.parent_id
          ~child_depth:spec.depth
          ~child_lineage:spec.lineage ~resume_from:spec.resume_from ~control_dir:directory
      | None ->
        child_main session_dir spec.id provider_model models_path ~profile ~thinking
          ~role ~role_prompt prompt (Option.get !result_path) (Option.get !error_path)
          ~tools ~tool_capability ~max_turns ~parent_id:spec.parent_id
          ~child_depth:spec.depth
          ~child_lineage:spec.lineage ~resume_from:spec.resume_from);
      Unix._exit 1)
    else if pid < 0 then (
      remove (Option.get !result_path);
      remove (Option.get !error_path);
      Error "subagent fork failed")
    else
      let untrack = Cancel.track_pid ~group_fallback:true pid in
      if Cancel.cancel_requested () then (
        terminate_process_tree pid;
        reap_child pid;
        untrack ();
        remove (Option.get !result_path);
        remove (Option.get !error_path);
        Error Cancel.cancellation_message)
      else
        Ok
          { spec; pid; result_path = Option.get !result_path;
            error_path = Option.get !error_path; untrack }
  with exn ->
    if !in_child then (
      (match !error_path with
       | Some path -> ignore (Util.write_text path (Printexc.to_string exn))
       | None -> ());
      Unix._exit 1)
    else (
      (match !result_path with Some path -> remove path | None -> ());
      (match !error_path with Some path -> remove path | None -> ());
      Error (Printexc.to_string exn))

let abort_child child =
  terminate_process_tree child.pid;
  reap_child child.pid;
  child.untrack ();
  remove child.result_path;
  remove child.error_path;
  ignore (adjust_active_count (-1))

let wait_child_result child deadline =
  Fun.protect
    ~finally:(fun () ->
      ignore (adjust_active_count (-1));
      child.untrack ();
      remove child.result_path;
      remove child.error_path)
    (fun () ->
      match wait_child ~session_id:child.spec.id child.pid deadline with
      | Error error ->
        let detail =
          match Util.read_text child.error_path with
          | Ok text -> String.trim text
          | Error _ -> ""
        in
        if detail = "" then Error error else Error (error ^ ": " ^ detail)
      | Ok () -> (
        match Util.read_text child.result_path with
        | Ok reply -> Ok { spec = child.spec; reply }
        | Error error -> Error error))

type background_end =
  | Background_exited of Unix.process_status option
  | Background_timeout

let merge_progress_sidecar tracked =
  let path = Filename.concat tracked.control_dir "progress.json" in
  match Util.read_text ~max_bytes:max_progress_bytes path with
  | Error _ -> ()
  | Ok text -> (
    try
      let json = Yojson.Basic.from_string text in
      let string_field name =
        match Util.field name json with
        | Some (`String value) -> Some value
        | _ -> None
      in
      (match string_field "phase" with
       | Some value -> tracked.progress.phase <- value
       | None -> ());
      (match string_field "lastText" with
       | Some value -> tracked.progress.last_text <- value
       | None -> ());
      (match Util.field "lastTool" json with
       | Some (`String value) -> tracked.progress.last_tool <- Some value
       | _ -> tracked.progress.last_tool <- None);
      (match Util.field "lastToolSummary" json with
       | Some (`String value) -> tracked.progress.last_tool_summary <- Some value
       | _ -> tracked.progress.last_tool_summary <- None);
      (match Util.field "toolCount" json with
       | Some (`Int value) when value >= 0 -> tracked.progress.tool_count <- value
       | _ -> ());
      (match Util.field "updated" json with
       | Some (`Float value) when value > 0. -> tracked.progress.updated <- value
       | Some (`Int value) when value > 0 ->
         tracked.progress.updated <- float_of_int value
       | _ -> ())
    with Yojson.Json_error _ -> ())

let with_error_detail base detail =
  match detail with
  | Some detail when String.trim detail <> "" -> base ^ ": " ^ detail
  | _ -> base

let finalize_background_locked tracked ended_by =
  if tracked.progress.status = Running then (
    terminate_process_tree tracked.child.pid;
    merge_progress_sidecar tracked;
    let result =
      read_prefix ~max_bytes:max_preview_bytes tracked.child.result_path
    in
    let error_detail =
      match read_prefix ~max_bytes:max_preview_bytes tracked.child.error_path with
      | Ok text when String.trim text <> "" -> Some text
      | _ -> None
    in
    let status, error, result_preview =
      if tracked.cancel_requested || Cancel.cancel_requested () then
        Cancelled, Some "subagent cancelled", None
      else
        match ended_by with
        | Background_timeout ->
          Timed_out,
          Some
            (Printf.sprintf
               "subagent timed out. Use subagent status id=%s to check progress, or action \"resume\" id=%s to continue."
               tracked.child.spec.id tracked.child.spec.id),
          None
        | Background_exited wait_status -> (
          match wait_status with
          | Some (Unix.WEXITED 0) -> (
            match result with
            | Ok reply ->
              Completed, None,
              Some (truncate_text ~max_bytes:max_preview_bytes reply)
            | Error error ->
              Failed,
              Some
                (with_error_detail
                   ("subagent exited without a result: " ^ error) error_detail),
              None)
          | Some (Unix.WEXITED code) ->
            Failed,
            Some
              (with_error_detail
                 (Printf.sprintf "subagent exited with status %d" code) error_detail),
            None
          | Some (Unix.WSIGNALED signal) ->
            Failed,
            Some
              (with_error_detail
                 (Printf.sprintf "subagent killed by signal %d" signal) error_detail),
            None
          | Some (Unix.WSTOPPED signal) ->
            Failed,
            Some
              (with_error_detail
                 (Printf.sprintf "subagent stopped by signal %d" signal) error_detail),
            None
          | None ->
            Failed,
            Some
              (with_error_detail "subagent child status is unavailable" error_detail),
            None)
    in
    tracked.progress.status <- status;
    ignore (adjust_active_count (-1));
    tracked.progress.phase <- status_name status;
    tracked.progress.error <- error;
    tracked.progress.result_preview <- result_preview;
    tracked.progress.updated <- Unix.gettimeofday ();
    tracked.ended_at <- Some tracked.progress.updated;
    tracked.child.untrack ();
    ignore (write_progress tracked.control_dir tracked.child.spec.id tracked.progress);
    remove_tree tracked.control_dir)

let finalize_background tracked ended_by =
  with_registry (fun () -> finalize_background_locked tracked ended_by)

let rec wait_background_pid pid flags =
  try Unix.waitpid flags pid with
  | Unix.Unix_error (Unix.EINTR, _, _) -> wait_background_pid pid flags

let rec watch_background tracked =
  if Unix.gettimeofday () >= tracked.deadline then (
    terminate_process_tree tracked.child.pid;
    let _ =
      try Some (snd (wait_background_pid tracked.child.pid [])) with
      | Unix.Unix_error (Unix.ECHILD, _, _) -> None
    in
    finalize_background tracked Background_timeout)
  else
    try
      let waited, status = wait_background_pid tracked.child.pid [Unix.WNOHANG] in
      if waited = 0 then (
        sleep_seconds 0.05;
        watch_background tracked)
      else (
        terminate_process_tree tracked.child.pid;
        finalize_background tracked (Background_exited (Some status)))
    with Unix.Unix_error (Unix.ECHILD, _, _) ->
      finalize_background tracked (Background_exited None)

let start_background_watcher tracked =
  let gate = Mutex.create () in
  Mutex.lock gate;
  try
    let thread =
      Thread.create
        (fun () ->
          Mutex.lock gate;
          Mutex.unlock gate;
          watch_background tracked)
        ()
    in
    tracked.watcher <- Some thread;
    Mutex.unlock gate
  with exn ->
    Mutex.unlock gate;
    tracked.watcher <- None;
    ignore (Printexc.to_string exn)

let poll_background_locked tracked =
  if tracked.progress.status = Running && tracked.watcher = None then (
    if Unix.gettimeofday () >= tracked.deadline then (
      terminate_process_tree tracked.child.pid;
      let _ =
        try Some (snd (wait_background_pid tracked.child.pid [])) with
        | Unix.Unix_error (Unix.ECHILD, _, _) -> None
      in
      finalize_background_locked tracked Background_timeout)
    else
      try
        let waited, status =
          wait_background_pid tracked.child.pid [Unix.WNOHANG]
        in
        if waited <> 0 then (
          terminate_process_tree tracked.child.pid;
          finalize_background_locked tracked (Background_exited (Some status)))
      with Unix.Unix_error (Unix.ECHILD, _, _) ->
        finalize_background_locked tracked (Background_exited None))

let poll_tracked_children_locked () =
  List.iter poll_background_locked !tracked_children

let evict_terminal_locked () =
  poll_tracked_children_locked ();
  let needed =
    if List.length !tracked_children >= max_tracked_children then
      List.length !tracked_children - max_tracked_children + 1
    else 0
  in
  if needed > 0 then (
    let terminal =
      !tracked_children
      |> List.rev
      |> List.filter (fun tracked -> tracked.progress.status <> Running)
    in
    let rec take count values =
      if count <= 0 then []
      else
        match values with
        | [] -> []
        | value :: rest -> value :: take (count - 1) rest
    in
    let victims = take needed terminal in
    if List.length victims < needed then
      Error "subagent control history is full; cancel or wait for running children"
    else (
      List.iter (fun tracked -> remove_tree tracked.control_dir) victims;
      tracked_children :=
        List.filter (fun tracked -> not (List.memq tracked victims))
          !tracked_children;
      Ok ()))
  else Ok ()

let request_background_cancel ?reason tracked =
  let was_running =
    with_registry (fun () ->
        if tracked.progress.status <> Running then false
        else (
          tracked.cancel_requested <- true;
          tracked.cancel_reason <- reason;
          true))
  in
  if was_running then (
    terminate_process_tree tracked.child.pid;
    (match tracked.watcher with
     | Some thread -> (try Thread.join thread with _ -> ())
     | None -> ());
    let still_running =
      with_registry (fun () -> tracked.progress.status = Running)
    in
    if still_running then (
      let status =
        try Some (snd (wait_background_pid tracked.child.pid [])) with
        | Unix.Unix_error (Unix.ECHILD, _, _) -> None
      in
      with_registry (fun () ->
          finalize_background_locked tracked (Background_exited status))))

let cleanup_tracked_on_exit () =
  let children =
    with_registry (fun () ->
        registry_closing := true;
        !tracked_children)
  in
  List.iter request_background_cancel children;
  with_registry (fun () -> tracked_children := [])

let run_batch ?resume_from session_dir parent_id provider_model models_path ~profile ~thinking
    ~role ~role_prompt ~tools ~tool_capability ~max_turns ~depth ~lineage tasks deadline =
  let rec prepare acc = function
    | [] -> Ok (List.rev acc)
    | (index, prompt) :: rest -> (
      match prepare_child ?resume_from parent_id index ~depth ~lineage with
      | Error error -> Error error
      | Ok spec -> prepare ((spec, prompt) :: acc) rest)
  in
  let* prepared = prepare [] (List.mapi (fun index prompt -> index, prompt) tasks) in
  let rec spawn acc = function
    | [] -> Ok (List.rev acc)
    | (spec, prompt) :: rest -> (
      if Cancel.cancel_requested () then (
        List.iter abort_child acc;
        Error Cancel.cancellation_message)
      else
      match
        spawn_child session_dir provider_model models_path ~profile ~thinking ~role
          ~role_prompt spec prompt ~tools ~tool_capability ~max_turns ()
      with
      | Error error ->
        List.iter abort_child acc;
        Error error
      | Ok child ->
        ignore (adjust_active_count 1);
        spawn (child :: acc) rest)
  in
  let* children = spawn [] prepared in
  let first_error = ref None in
  let rec collect acc = function
    | [] -> (
      match !first_error with
      | Some error -> Error error
      | None -> Ok (List.rev acc))
    | child :: rest -> (
      match wait_child_result child deadline with
      | Error error ->
        if !first_error = None then first_error := Some error;
        collect acc rest
      | Ok result -> collect (result :: acc) rest)
  in
  collect [] children

let rec run_batches ?resume_from session_dir parent_id provider_model models_path ~profile ~thinking
    ~role ~role_prompt ~tools ~tool_capability ~max_turns ~depth ~lineage timeout tasks
    acc =
  if Cancel.cancel_requested () then Error Cancel.cancellation_message
  else
  match tasks with
  | [] -> Ok (List.concat (List.rev acc))
  | _ ->
    let batch, rest =
      let rec take count values =
        if count = 0 then ([], values)
        else
          match values with
          | [] -> ([], [])
          | value :: rest ->
            let batch, remaining = take (count - 1) rest in
            (value :: batch, remaining)
      in
      take 4 tasks
    in
    let deadline = Unix.gettimeofday () +. float_of_int timeout in
    let* results =
      run_batch ?resume_from session_dir parent_id provider_model models_path ~profile ~thinking
        ~role ~role_prompt ~tools ~tool_capability ~max_turns ~depth ~lineage batch
        deadline
    in
    run_batches ?resume_from session_dir parent_id provider_model models_path ~profile ~thinking
      ~role ~role_prompt ~tools ~tool_capability ~max_turns ~depth ~lineage timeout rest
      (results :: acc)

let subagent_max_turns () =
  let env =
    match Sys.getenv_opt "BOILERPLATE_SUBAGENT_MAX_TURNS" with
    | Some _ -> "BOILERPLATE_SUBAGENT_MAX_TURNS"
    | None -> "BOILERPLATE_MAX_TURNS"
  in
  Util.timeout_seconds ~env ~default:default_max_turns

let effective_model_options ~profile ~thinking selected_metadata =
  match selected_metadata with
  | Some (metadata : Model_profile.metadata) ->
    let profile =
      match profile with
      | Some _ -> profile
      | None -> metadata.Model_profile.profile
    in
    let thinking =
      match thinking with
      | Some _ -> thinking
      | None -> Some metadata.Model_profile.thinking
    in
    profile, thinking
  | None -> profile, thinking

let execute_detailed_with_options ?(tools = []) ?tool_capability ?timeout_seconds ?role
    ?role_prompt ?resume_from ~profile ~thinking ~session_dir ~parent_id ~provider_model
    ~models_path tasks =
  if tasks = [] then Error "subagent requires at least one task"
  else if role = None && role_prompt <> None then
    Error "subagent role prompt requires a role name"
  else
    let* timeout =
      match timeout_seconds with
      | Some seconds when seconds > 0 -> Ok seconds
      | Some _ -> Error "timeout_seconds must be a positive integer"
      | None -> Util.timeout_seconds ~env:"BOILERPLATE_SUBAGENT_TIMEOUT" ~default:default_timeout_seconds
    in
    let* depth, max_depth, lineage =
      Subagent_depth.current_context ~parent_id
    in
    let* () = Subagent_depth.validate_invocation ~depth ~max_depth in
    let* () = Subagent_depth.validate_allowlist ~depth ~max_depth ~tools in
    let configured_default =
      match Sys.getenv_opt "BOILERPLATE_PROFILE" with
      | Some name when name <> "" -> true
      | _ -> false
    in
    let selected =
      Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
    in
    let* selected_metadata =
      match selected with
      | Ok selected -> Ok (Some selected.Model.effective.metadata)
      | Error error ->
        if provider_model = "" || profile <> None || thinking <> None || configured_default then
          Error error
        else Ok None
    in
    let profile, thinking =
      effective_model_options ~profile ~thinking selected_metadata
    in
    let* tool_capability =
      match tools, tool_capability with
      | [], _ -> Ok None
      | _ :: _, None -> Error "subagent tools require a tool capability"
      | _ :: _, Some capability ->
        Result.map (fun capability -> Some capability)
          (prepare_capability ~depth ~max_depth ~tools capability)
    in
    let* max_turns =
      if tools = [] then Ok None
      else Result.map Option.some (subagent_max_turns ())
    in
    let* () = validate_resume_source ~session_dir ~parent_id resume_from in
    let* results =
      run_batches ?resume_from session_dir parent_id provider_model models_path ~profile ~thinking
        ~role ~role_prompt ~tools ~tool_capability ~max_turns ~depth ~lineage
        timeout tasks []
    in
    let output =
      results
      |> List.mapi (fun index result ->
             Printf.sprintf "[Task %d]\n%s" (index + 1) result.reply)
      |> String.concat "\n\n"
    in
    (* Direct provider/model errors are deferred to the child. If selection did
       not yield metadata, use the loader's effective defaults below. *)
    let profile_json =
      match selected_metadata with
      | Some metadata -> (
        match metadata.Model_profile.profile with
        | Some name -> `String name
        | None -> `Null)
      | None -> `Null
    in
    let thinking_json =
      match selected_metadata with
      | Some metadata -> `String metadata.Model_profile.thinking
      | None -> `String "off"
    in
    let lineage_json lineage =
      `List (List.map (fun id -> `String id) lineage)
    in
    let details =
      `Assoc
        ["children",
         `List
           (List.map
              (fun result ->
                let spec = result.spec in
                `Assoc
                  ["id", `String spec.id;
                   "capabilities", `List (List.map (fun name -> `String name) tools);
                   "profile", profile_json;
                   "thinking", thinking_json;
                   "agent", option_string role;
                   "depth", `Int spec.depth;
                   "lineage", lineage_json spec.lineage;
                   "parent", `String spec.parent_id;
                   "timeout_seconds", `Int timeout])
              results);
         "depth", `Int depth;
         "max_depth", `Int max_depth;
         "lineage", lineage_json lineage;
         "parent", `String parent_id;
         "allowed_tools", `List (List.map (fun name -> `String name) tools);
         "agent", option_string role;
         "timeout_seconds", `Int timeout]
    in
    Ok
      ({ Tool.stdout = output; stderr = ""; exit_code = 0; truncated = false }, details)

let execute_detailed ?tools ?tool_capability ?timeout_seconds ?role ?role_prompt ?resume_from
    ~session_dir ~parent_id ~provider_model ~models_path tasks =
  execute_detailed_with_options ?tools ?tool_capability ?timeout_seconds ?role ?role_prompt
    ?resume_from ~profile:None ~thinking:None ~session_dir ~parent_id ~provider_model
    ~models_path tasks

let execute_with_options ~profile ~thinking ~session_dir ~parent_id ~provider_model
    ~models_path ~tasks =
  Result.map fst
    (execute_detailed_with_options ~tools:[] ~profile ~thinking ~session_dir ~parent_id
       ~provider_model ~models_path tasks)

let execute ?tools ?tool_capability ?timeout_seconds ?role ?role_prompt ?resume_from
    ~session_dir ~parent_id ~provider_model ~models_path tasks =
  Result.map fst
    (execute_detailed ?tools ?tool_capability ?timeout_seconds ?role ?role_prompt
       ?resume_from ~session_dir ~parent_id ~provider_model ~models_path tasks)

let canonical_session_directory path =
  try
    let resolved = Unix.realpath path in
    if (Unix.lstat resolved).Unix.st_kind = Unix.S_DIR then Ok resolved
    else Error (path ^ " is not a directory")
  with
  | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
  | Sys_error message -> Error message

let create_control_directory session_dir =
  try
    let path =
      Filename.temp_file ~temp_dir:session_dir ".subagent-control" ".tmp"
    in
    Sys.remove path;
    Unix.mkdir path 0o700;
    (try Unix.mkdir (steering_directory path) 0o700 with
     | exn ->
       remove_tree path;
       raise exn);
    Ok path
  with
  | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
  | Sys_error message -> Error message

let elapsed_seconds start finish =
  max 0 (int_of_float (finish -. start))

let tracked_entry tracked =
  merge_progress_sidecar tracked;
  let now = Unix.gettimeofday () in
  let finish = Option.value ~default:now tracked.ended_at in
  let updated_age = max 0 (int_of_float (now -. tracked.progress.updated)) in
  let id = tracked.child.spec.id in
  let json =
    match progress_json id tracked.progress with
    | `Assoc fields ->
      `Assoc
        (fields
         @ ["elapsedSeconds", `Int (elapsed_seconds tracked.started_at finish);
            "updatedAgeSeconds", `Int updated_age;
            "agent", option_string tracked.role;
            "cancelReason", option_string tracked.cancel_reason;
            "timeoutSeconds", `Int tracked.timeout_seconds;
            "timeout_seconds", `Int tracked.timeout_seconds])
    | json -> json
  in
  let line =
    Printf.sprintf
      "id=%s sessionId=%s status=%s phase=%s elapsedSeconds=%d updatedAgeSeconds=%d"
      id id (status_name tracked.progress.status)
      (truncate_text ~max_bytes:128 tracked.progress.phase)
      (elapsed_seconds tracked.started_at finish) updated_age
  in
  let line =
    if tracked.progress.last_text = "" then line
    else
      line ^ " lastText="
      ^ truncate_text ~max_bytes:256 tracked.progress.last_text
  in
  json, line

let control_agent entries =
  let agents =
    List.map
      (fun (json, _) ->
        match Util.field "agent" json with
        | Some (`String name) -> Some name
        | _ -> None)
      entries
  in
  match agents with
  | [] -> None
  | first :: rest when List.for_all (fun agent -> agent = first) rest -> first
  | _ -> None

let control_result ~agent ?(extra_fields = []) action parent_id entries =
  let lines = List.map snd entries in
  let original =
    if lines = [] then "No tracked subagent children." else String.concat "\n" lines
  in
  let truncated = String.length original > max_stdout_bytes in
  let stdout = truncate_text ~max_bytes:max_stdout_bytes original in
  let details =
    `Assoc
      (["action", `String action;
        "agent", option_string agent;
        "parent", `String (truncate_text ~max_bytes:256 parent_id);
        "children", `List (List.map fst entries);
        "processScope", `String "this-process";
        "truncated", `Bool truncated]
       @ extra_fields)
  in
  { Tool.stdout; stderr = ""; exit_code = 0; truncated }, details

let find_tracked ~session_dir ~parent_id ?id () =
  List.find_opt
    (fun tracked ->
      tracked.session_dir = session_dir
      && tracked.child.spec.parent_id = parent_id
      &&
      match id with
      | None -> true
      | Some id -> tracked.child.spec.id = id)
    !tracked_children

let start_detailed_with_options ?(action = "start") ?(tools = []) ?tool_capability
    ?timeout_seconds ?role ?role_prompt ?resume_from ~profile ~thinking ~session_dir
    ~parent_id ~provider_model ~models_path tasks =
  if tasks = [] then Error "subagent requires at least one task"
  else if List.length tasks > 4 then
    Error (Printf.sprintf "subagent %s accepts at most 4 tasks" action)
  else if role = None && role_prompt <> None then
    Error "subagent role prompt requires a role name"
  else
    let* timeout =
      match timeout_seconds with
      | Some seconds when seconds > 0 -> Ok seconds
      | Some _ -> Error "timeout_seconds must be a positive integer"
      | None -> Util.timeout_seconds ~env:"BOILERPLATE_SUBAGENT_TIMEOUT" ~default:default_timeout_seconds
    in
    let* depth, max_depth, lineage =
      Subagent_depth.current_context ~parent_id
    in
    let* () = Subagent_depth.validate_invocation ~depth ~max_depth in
    let* () = Subagent_depth.validate_allowlist ~depth ~max_depth ~tools in
    let configured_default =
      match Sys.getenv_opt "BOILERPLATE_PROFILE" with
      | Some name when name <> "" -> true
      | _ -> false
    in
    let selected =
      Model.load_selected ?profile ?thinking ~path:models_path ~provider_model ()
    in
    let* selected_metadata =
      match selected with
      | Ok selected -> Ok (Some selected.Model.effective.metadata)
      | Error error ->
        if provider_model = "" || profile <> None || thinking <> None
           || configured_default
        then Error error
        else Ok None
    in
    let profile, thinking =
      effective_model_options ~profile ~thinking selected_metadata
    in
    let* tool_capability =
      match tools, tool_capability with
      | [], _ -> Ok None
      | _ :: _, None -> Error "subagent tools require a tool capability"
      | _ :: _, Some capability ->
        Result.map (fun capability -> Some capability)
          (prepare_capability ~depth ~max_depth ~tools capability)
    in
    let* max_turns = subagent_max_turns () in
    let* session_dir = canonical_session_directory session_dir in
    let* () = validate_resume_source ~session_dir ~parent_id resume_from in
    let started = ref [] in
    let spawn_result =
      with_registry (fun () ->
          if !registry_closing then Error "subagent control is shutting down"
          else
            let rec spawn_all index = function
            | [] -> Ok ()
            | prompt :: rest -> (
              match evict_terminal_locked () with
              | Error error -> Error error
              | Ok () -> (
                match
                  prepare_background_child ?resume_from session_dir parent_id index ~depth
                    ~lineage 16
                with
                | Error error -> Error error
                | Ok spec -> (
                  match create_control_directory session_dir with
                  | Error error -> Error error
                  | Ok control_dir -> (
                    let progress = new_progress () in
                    match write_progress control_dir spec.id progress with
                    | Error error ->
                      remove_tree control_dir;
                      Error error
                    | Ok () -> (
                      let started_at = Unix.gettimeofday () in
                      match
                        spawn_child session_dir provider_model models_path ~profile
                          ~thinking ~role ~role_prompt spec prompt ~tools
                          ~tool_capability ~max_turns:(Some max_turns) ~control_dir ()
                      with
                      | Error error ->
                        remove_tree control_dir;
                        Error error
                      | Ok child ->
                        ignore (adjust_active_count 1);
                        let tracked =
                          { child; role; session_dir; control_dir; started_at;
                            deadline = started_at +. float_of_int timeout;
                            timeout_seconds = timeout; watcher = None;
                            cancel_requested = false; cancel_reason = None;
                            ended_at = None;
                            progress; next_steer = 0 }
                        in
                        tracked_children := tracked :: !tracked_children;
                        started := tracked :: !started;
                        start_background_watcher tracked;
                        spawn_all (index + 1) rest)))))
          in
          spawn_all 0 tasks)
    in
    match spawn_result with
    | Error error ->
      List.iter request_background_cancel !started;
      with_registry (fun () ->
          tracked_children :=
            List.filter (fun tracked -> not (List.memq tracked !started))
              !tracked_children);
      Error error
    | Ok () ->
      with_registry (fun () ->
          let entries =
            !started |> List.rev |> List.map (fun tracked -> tracked_entry tracked)
          in
          Ok
            (control_result ~agent:role
               ~extra_fields:["timeout_seconds", `Int timeout]
               action parent_id entries))

let status_detailed_impl ~running_only ~session_dir ~parent_id ?id () =
  let* session_dir = canonical_session_directory session_dir in
  with_registry (fun () ->
      poll_tracked_children_locked ();
      let children =
        !tracked_children
        |> List.filter (fun tracked ->
               tracked.session_dir = session_dir
               && tracked.child.spec.parent_id = parent_id
               && (not running_only || tracked.progress.status = Running)
               &&
               match id with
               | None -> true
               | Some id -> tracked.child.spec.id = id)
      in
      match id, children with
      | Some id, [] -> Error ("unknown subagent child: " ^ id)
      | _ ->
        let entries = List.map (fun tracked -> tracked_entry tracked) children in
        Ok (control_result ~agent:(control_agent entries) "status" parent_id entries))

let status_detailed ~session_dir ~parent_id ?id () =
  status_detailed_impl ~running_only:false ~session_dir ~parent_id ?id ()

let active_status ~session_dir ~parent_id () =
  let* _, details =
    status_detailed_impl ~running_only:true ~session_dir ~parent_id ()
  in
  match Util.field "children" details with
  | Some (`List children) -> Ok children
  | _ -> Error "subagent status details are missing children"

let steer_detailed ~session_dir ~parent_id ~id ~message =
  if String.trim message = "" then Error "subagent steer message must be non-empty"
  else if String.length message > max_steer_bytes then
    Error (Printf.sprintf "subagent steer message exceeds %d bytes" max_steer_bytes)
  else
    let* session_dir = canonical_session_directory session_dir in
    with_registry (fun () ->
        poll_tracked_children_locked ();
        match find_tracked ~session_dir ~parent_id ~id () with
        | None -> Error ("unknown subagent child: " ^ id)
        | Some tracked ->
          if tracked.progress.status <> Running || tracked.cancel_requested
             || not (process_is_live tracked.child.pid)
          then Error ("subagent child is not running: " ^ id)
          else
            with_steering_lock tracked.control_dir (fun () ->
                if Sys.file_exists (steering_closed_path tracked.control_dir) then
                  Error ("subagent child is not running: " ^ id)
                else if pending_steer_count tracked.control_dir >= max_steer_queue then
                  Error "subagent steering queue is full"
                else
                  let sequence = tracked.next_steer in
                  let name = Printf.sprintf "message-%06d" sequence in
                  let path =
                    Filename.concat (steering_directory tracked.control_dir) name
                  in
                  match
                    write_atomic path (steering_directory tracked.control_dir) message
                  with
                  | Error error -> Error error
                  | Ok () ->
                    tracked.next_steer <- tracked.next_steer + 1;
                    let queued = pending_steer_count tracked.control_dir in
                    let entries = [tracked_entry tracked] in
                    Ok
                      (control_result ~agent:(control_agent entries)
                         ~extra_fields:
                           ["steerQueued", `Int queued;
                            "steerSequence", `Int sequence]
                         "steer" parent_id entries)))

let cancel_detailed ~session_dir ~parent_id ~id ?reason () =
  let* () =
    match reason with
    | None -> Ok ()
    | Some value when String.trim value = "" ->
      Error "subagent cancel reason must be non-empty"
    | Some value when String.length value > 256 ->
      Error "subagent cancel reason exceeds 256 bytes"
    | Some _ -> Ok ()
  in
  let* session_dir = canonical_session_directory session_dir in
  let target =
    with_registry (fun () ->
        poll_tracked_children_locked ();
        find_tracked ~session_dir ~parent_id ~id ())
  in
  match target with
  | None -> Error ("unknown subagent child: " ^ id)
  | Some tracked ->
    let already_finished =
      with_registry (fun () -> tracked.progress.status <> Running)
    in
    if not already_finished then request_background_cancel ?reason tracked;
    with_registry (fun () ->
        if tracked.progress.status = Running then
          Error ("could not cancel subagent child: " ^ id)
        else
          let entries = [tracked_entry tracked] in
          Ok
            (control_result ~agent:(control_agent entries)
               ~extra_fields:["alreadyFinished", `Bool already_finished]
               "cancel" parent_id entries))

let read_detailed ~tail ~session_dir ~parent_id ~id ~entry_id ~offset ~limit =
  let* session_dir = canonical_session_directory session_dir in
  let tracked_dir =
    with_registry (fun () ->
        poll_tracked_children_locked ();
        match find_tracked ~session_dir ~parent_id ~id () with
        | Some tracked -> Some tracked.session_dir
        | None -> None)
  in
  let read_from dir =
    let* output =
      Recall.read_session ~tail ~session_dir:dir ~id ~entry_id ~offset ~limit
    in
    Ok
      (output,
       `Assoc
         ["action", `String "read";
          "id", `String id;
          "sessionId", `String id;
          "tail", `Bool tail])
  in
  match tracked_dir with
  | Some dir -> read_from dir
  | None -> (
    match Store.read ~session_dir ~id with
    | Ok session ->
      if
        match Session.subagent session with
        | Some { Session.parent_id = marker_parent; _ } -> marker_parent = parent_id
        | None -> false
      then read_from session_dir
      else Error ("unknown subagent child: " ^ id)
    | Error error -> Error error)

let wait_detailed ~session_dir ~parent_id ~id ?timeout_seconds () =
  let* () =
    match timeout_seconds with
    | Some seconds when seconds <= 0 ->
      Error "subagent wait timeout_seconds must be a positive integer"
    | _ -> Ok ()
  in
  let* session_dir = canonical_session_directory session_dir in
  let start = Unix.gettimeofday () in
  let* child_deadline =
    with_registry (fun () ->
        poll_tracked_children_locked ();
        match find_tracked ~session_dir ~parent_id ~id () with
        | Some tracked -> Ok tracked.deadline
        | None -> Error ("unknown subagent child: " ^ id))
  in
  let deadline =
    match timeout_seconds with
    | Some seconds -> start +. float_of_int seconds
    | None -> child_deadline
  in
  let snapshot () =
    with_registry (fun () ->
        poll_tracked_children_locked ();
        match find_tracked ~session_dir ~parent_id ~id () with
        | Some tracked -> Some (tracked, tracked_entry tracked)
        | None -> None)
  in
  let rec loop last_entry () =
    match snapshot () with
    | Some (tracked, entry) when tracked.progress.status <> Running ->
      let entries = [ entry ] in
      Ok
        (control_result ~agent:(control_agent entries)
           ~extra_fields:
             ["waitedTimedOut", `Bool false;
              "waitedSeconds", `Int (int_of_float (Unix.gettimeofday () -. start))]
           "wait" parent_id entries)
    | Some (_, entry) ->
      if Unix.gettimeofday () >= deadline then
        let entries = [ entry ] in
        Ok
          (control_result ~agent:(control_agent entries)
             ~extra_fields:
               ["waitedTimedOut", `Bool true;
                "waitedSeconds", `Int (int_of_float (Unix.gettimeofday () -. start))]
             "wait" parent_id entries)
      else (
        Thread.delay 0.1;
        loop (Some entry) ())
    | None ->
      (match last_entry with
      | Some entry ->
        let entries = [ entry ] in
        Ok
          (control_result ~agent:(control_agent entries)
             ~extra_fields:
               ["waitedTimedOut", `Bool true;
                "waitedSeconds", `Int (int_of_float (Unix.gettimeofday () -. start))]
             "wait" parent_id entries)
      | None -> Error ("unknown subagent child: " ^ id))
  in
  loop (Option.map snd (snapshot ())) ()

let () = at_exit cleanup_tracked_on_exit
