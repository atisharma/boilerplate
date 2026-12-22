let ( let* ) = Result.bind

let remove path = try Sys.remove path with Sys_error _ -> ()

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
    let execute_detailed ~provider_model ~models_path ~session_dir ~id ~call =
      if List.mem call.Model.name tools then
        capability.Agent_loop.execute_detailed ~provider_model ~models_path
          ~session_dir ~id ~call
      else Error ("subagent tool is not allowed: " ^ call.Model.name)
    in
    Ok
      ({ Agent_loop.schemas = schemas; execute_detailed;
         output_text = capability.Agent_loop.output_text }
        : Agent_loop.tool_capability)

let child_main session_dir id provider_model models_path ~profile ~thinking prompt
    result_path error_path ~tools ~tool_capability ~max_turns ~child_depth
    ~child_lineage =
  let finish result =
    match result with
    | Ok reply ->
      let _ = Util.write_text result_path reply in
      exit 0
    | Error error ->
      let _ = Util.write_text error_path error in
      exit 1
  in
  try
    Unix.putenv "OCAML_AGENT_SUBAGENT_DEPTH" (string_of_int child_depth);
    Unix.putenv "OCAML_AGENT_SUBAGENT_LINEAGE"
      (String.concat "," child_lineage);
    match Store.create ~session_dir ~id ~cwd:(Sys.getcwd ()) with
    | Error error -> finish (Error error)
    | Ok _ -> (
      match Model.load_selected_capability ?profile ?thinking ~path:models_path
              ~provider_model ()
      with
      | Error error -> finish (Error error)
      | Ok loaded -> (
        match Prompt_runtime.load () with
        | Error error -> finish (Error error)
        | Ok system_prompt ->
          let store = Store.jsonl ~session_dir in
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

type child_spec = {
  id : string;
  parent_id : string;
  depth : int;
  lineage : string list;
}

type child_process = {
  spec : child_spec;
  pid : int;
  result_path : string;
  error_path : string;
}

type child_result = { spec : child_spec; reply : string }

let read_proc_line path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> Some (input_line channel))
  with Sys_error _ | End_of_file -> None

let child_pids pid =
  let path = Printf.sprintf "/proc/%d/task/%d/children" pid pid in
  match read_proc_line path with
  | None -> []
  | Some line ->
    String.split_on_char ' ' line
    |> List.filter_map (fun token ->
           let token = String.trim token in
           match int_of_string_opt token with
           | Some child when child > 0 -> Some child
           | _ -> None)

let rec collect_process_tree pid visited acc =
  if List.mem pid visited then acc
  else
    let visited = pid :: visited in
    let acc =
      List.fold_left
        (fun acc child -> collect_process_tree child visited acc)
        acc (child_pids pid)
    in
    pid :: acc

let process_tree_leaf_first pid = List.rev (collect_process_tree pid [] [])

let signal_pid pid signal =
  try Unix.kill pid signal with Unix.Unix_error _ -> ()

let signal_process_group pid signal =
  try Unix.kill (-pid) signal with Unix.Unix_error _ -> ()

let process_is_live pid =
  let path = Printf.sprintf "/proc/%d/stat" pid in
  match read_proc_line path with
  | None -> false
  | Some stat -> (
    match String.rindex_opt stat ')' with
    | None -> true
    | Some close ->
      let rest =
        String.sub stat (close + 1) (String.length stat - close - 1)
        |> String.trim
      in
      if rest = "" then true
      else
        match rest.[0] with
        | 'Z' | 'X' | 'x' -> false
        | _ -> true)

let rec wait_for_processes pids deadline =
  let live = List.filter process_is_live pids in
  if live <> [] && Unix.gettimeofday () < deadline then (
    ignore (Unix.select [] [] [] 0.01);
    wait_for_processes live deadline)

let terminate_process_tree pid =
  let pids = process_tree_leaf_first pid in
  List.iter (fun pid -> signal_pid pid Sys.sigterm) pids;
  signal_process_group pid Sys.sigterm;
  ignore (Unix.select [] [] [] 0.1);
  List.iter (fun pid -> signal_pid pid Sys.sigkill) pids;
  signal_process_group pid Sys.sigkill;
  wait_for_processes pids (Unix.gettimeofday () +. 1.0)

let rec reap_child pid =
  try ignore (Unix.waitpid [] pid) with
  | Unix.Unix_error (Unix.EINTR, _, _) -> reap_child pid

let rec wait_child pid deadline =
  if Unix.gettimeofday () >= deadline then (
    terminate_process_tree pid;
    reap_child pid;
    Error "subagent timed out")
  else
    let waited, status = Unix.waitpid [Unix.WNOHANG] pid in
    if waited = 0 then (
      Unix.sleep 1;
      wait_child pid deadline)
    else
      match status with
      | Unix.WEXITED 0 -> Ok ()
      | Unix.WEXITED code -> Error (Printf.sprintf "subagent exited with status %d" code)
      | Unix.WSIGNALED signal -> Error (Printf.sprintf "subagent killed by signal %d" signal)
      | Unix.WSTOPPED signal -> Error (Printf.sprintf "subagent stopped by signal %d" signal)

let prepare_child parent_id index ~depth ~lineage =
  let id =
    Printf.sprintf "%s-sub-%d-%06x" parent_id index (Random.State.int random_state 0x1000000)
  in
  match Subagent_depth.child_context ~parent_id ~child_id:id ~depth ~lineage with
  | Error error -> Error error
  | Ok (child_depth, child_lineage) ->
    Ok { id; parent_id; depth = child_depth; lineage = child_lineage }

let spawn_child session_dir provider_model models_path ~profile ~thinking spec prompt
    ~tools ~tool_capability ~max_turns =
  let result_path = ref None in
  let error_path = ref None in
  let in_child = ref false in
  try
    let path = Filename.temp_file "ocaml-agent-subagent-result" ".txt" in
    result_path := Some path;
    let path = Filename.temp_file "ocaml-agent-subagent-error" ".txt" in
    error_path := Some path;
    let pid = Unix.fork () in
    if pid = 0 then (
      in_child := true;
      (try ignore (Unix.setsid ()) with Unix.Unix_error _ -> ());
      child_main session_dir spec.id provider_model models_path ~profile ~thinking prompt
        (Option.get !result_path) (Option.get !error_path) ~tools ~tool_capability
        ~max_turns ~child_depth:spec.depth ~child_lineage:spec.lineage)
    else if pid < 0 then (
      remove (Option.get !result_path);
      remove (Option.get !error_path);
      Error "subagent fork failed")
    else
      Ok
        { spec; pid; result_path = Option.get !result_path;
          error_path = Option.get !error_path }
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
  remove child.result_path;
  remove child.error_path

let wait_child_result child deadline =
  let result =
    match wait_child child.pid deadline with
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
      | Error error -> Error error)
  in
  remove child.result_path;
  remove child.error_path;
  result

let run_batch session_dir parent_id provider_model models_path ~profile ~thinking ~tools
    ~tool_capability ~max_turns ~depth ~lineage tasks deadline =
  let rec prepare acc = function
    | [] -> Ok (List.rev acc)
    | (index, prompt) :: rest -> (
      match prepare_child parent_id index ~depth ~lineage with
      | Error error -> Error error
      | Ok spec -> prepare ((spec, prompt) :: acc) rest)
  in
  let* prepared = prepare [] (List.mapi (fun index prompt -> index, prompt) tasks) in
  let rec spawn acc = function
    | [] -> Ok (List.rev acc)
    | (spec, prompt) :: rest -> (
      match
        spawn_child session_dir provider_model models_path ~profile ~thinking spec prompt
          ~tools ~tool_capability ~max_turns
      with
      | Error error ->
        List.iter abort_child acc;
        Error error
      | Ok child -> spawn (child :: acc) rest)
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

let rec run_batches session_dir parent_id provider_model models_path ~profile ~thinking ~tools
    ~tool_capability ~max_turns ~depth ~lineage timeout tasks acc =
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
      run_batch session_dir parent_id provider_model models_path ~profile ~thinking ~tools
        ~tool_capability ~max_turns ~depth ~lineage batch deadline
    in
    run_batches session_dir parent_id provider_model models_path ~profile ~thinking ~tools
      ~tool_capability ~max_turns ~depth ~lineage timeout rest (results :: acc)

let subagent_max_turns () =
  let env =
    match Sys.getenv_opt "OCAML_AGENT_SUBAGENT_MAX_TURNS" with
    | Some _ -> "OCAML_AGENT_SUBAGENT_MAX_TURNS"
    | None -> "OCAML_AGENT_MAX_TURNS"
  in
  Util.timeout_seconds ~env ~default:20

let execute_detailed_with_options ?(tools = []) ?tool_capability ~profile ~thinking
    ~session_dir ~parent_id ~provider_model ~models_path tasks =
  if tasks = [] then Error "subagent requires at least one task"
  else
    let* depth, max_depth, lineage =
      Subagent_depth.current_context ~parent_id
    in
    let* () = Subagent_depth.validate_invocation ~depth ~max_depth in
    let* () = Subagent_depth.validate_allowlist ~depth ~max_depth ~tools in
    let configured_default =
      match Sys.getenv_opt "OCAML_AGENT_PROFILE" with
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
    let* tool_capability =
      match tools, tool_capability with
      | [], _ -> Ok None
      | _ :: _, None -> Error "subagent tools require a tool capability"
      | _ :: _, Some capability ->
        Result.map (fun capability -> Some capability)
          (prepare_capability ~depth ~max_depth ~tools capability)
    in
    let* timeout =
      Util.timeout_seconds ~env:"OCAML_AGENT_SUBAGENT_TIMEOUT" ~default:60
    in
    let* max_turns = if tools = [] then Ok 20 else subagent_max_turns () in
    let* results =
      run_batches session_dir parent_id provider_model models_path ~profile ~thinking ~tools
        ~tool_capability ~max_turns ~depth ~lineage timeout tasks []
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
         "timeout_seconds", `Int timeout]
    in
    Ok
      ({ Tool.stdout = output; stderr = ""; exit_code = 0; truncated = false }, details)

let execute_detailed ?tools ?tool_capability ~session_dir ~parent_id ~provider_model
    ~models_path tasks =
  execute_detailed_with_options ?tools ?tool_capability ~profile:None ~thinking:None
    ~session_dir ~parent_id ~provider_model ~models_path tasks

let execute_with_options ~profile ~thinking ~session_dir ~parent_id ~provider_model ~models_path
    ~tasks =
  Result.map fst
    (execute_detailed_with_options ~tools:[] ~profile ~thinking ~session_dir ~parent_id
       ~provider_model ~models_path tasks)

let execute ?tools ?tool_capability ~session_dir ~parent_id ~provider_model ~models_path tasks =
  Result.map fst
    (execute_detailed ?tools ?tool_capability ~session_dir ~parent_id ~provider_model
       ~models_path tasks)
