let ( let* ) = Result.bind

let remove path = try Sys.remove path with Sys_error _ -> ()

let random_state = Random.State.make_self_init ()

let schema_name schema =
  match Util.field "function" schema with
  | Some function_json -> Util.string_field "name" function_json
  | None -> None

let prepare_capability ~tools (capability : Agent_loop.tool_capability) =
  if List.mem "subagent" tools then
    Error "nested subagent delegation is not allowed"
  else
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
        if call.Model.name = "subagent" then
          Error "nested subagent delegation is not allowed"
        else if List.mem call.Model.name tools then
          capability.Agent_loop.execute_detailed ~provider_model ~models_path
            ~session_dir ~id ~call
        else Error ("subagent tool is not allowed: " ^ call.Model.name)
      in
      Ok
        ({ Agent_loop.schemas = schemas; execute_detailed;
           output_text = capability.Agent_loop.output_text }
          : Agent_loop.tool_capability)

let child_main session_dir id provider_model models_path ~profile ~thinking prompt
    result_path error_path ~tools ~tool_capability ~max_turns =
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

let rec wait_child pid deadline =
  if Unix.gettimeofday () >= deadline then (
    (try Unix.kill (-pid) Sys.sigkill with Unix.Unix_error _ -> ());
    ignore (Unix.waitpid [] pid);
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

let run_child session_dir parent_id index provider_model models_path ~profile ~thinking prompt
    ~tools ~tool_capability ~max_turns =
  let id =
    Printf.sprintf "%s-sub-%d-%06x" parent_id index (Random.State.int random_state 0x1000000)
  in
  let result_path = Filename.temp_file "ocaml-agent-subagent-result" ".txt" in
  let error_path = Filename.temp_file "ocaml-agent-subagent-error" ".txt" in
  let pid = Unix.fork () in
  if pid = 0 then (
    ignore (Unix.setsid ());
    child_main session_dir id provider_model models_path ~profile ~thinking prompt
      result_path error_path ~tools ~tool_capability ~max_turns)
  else (pid, id, result_path, error_path)

let wait_child_result (pid, id, result_path, error_path) deadline =
  let result =
    match wait_child pid deadline with
    | Error error ->
      let detail =
        match Util.read_text error_path with
        | Ok text -> String.trim text
        | Error _ -> ""
      in
      if detail = "" then Error error else Error (error ^ ": " ^ detail)
    | Ok () -> (
      match Util.read_text result_path with
      | Ok reply -> Ok (id, reply)
      | Error error -> Error error)
  in
  remove result_path;
  remove error_path;
  result

let run_batch session_dir parent_id provider_model models_path ~profile ~thinking ~tools
    ~tool_capability ~max_turns tasks deadline =
  let children =
    List.mapi
      (fun index prompt ->
        run_child session_dir parent_id index provider_model models_path ~profile ~thinking prompt
          ~tools ~tool_capability ~max_turns)
      tasks
  in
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
    ~tool_capability ~max_turns timeout tasks acc =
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
        ~tool_capability ~max_turns batch deadline
    in
    run_batches session_dir parent_id provider_model models_path ~profile ~thinking ~tools
      ~tool_capability ~max_turns timeout rest (results :: acc)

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
  else if List.mem "subagent" tools then
    Error "nested subagent delegation is not allowed"
  else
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
        Result.map (fun capability -> Some capability) (prepare_capability ~tools capability)
    in
    let* timeout =
      Util.timeout_seconds ~env:"OCAML_AGENT_SUBAGENT_TIMEOUT" ~default:60
    in
    let* max_turns = if tools = [] then Ok 20 else subagent_max_turns () in
    let* results =
      run_batches session_dir parent_id provider_model models_path ~profile ~thinking ~tools
        ~tool_capability ~max_turns timeout tasks []
    in
    let output =
      results
      |> List.mapi (fun index (_, reply) -> Printf.sprintf "[Task %d]\n%s" (index + 1) reply)
      |> String.concat "\n\n"
    in
    (* Direct provider/model errors are deferred to the child. If selection did
       not yield metadata, use the loader's effective defaults below. *)
    let details =
      `Assoc
        ["children",
         `List
           (List.map
              (fun (id, _) ->
                `Assoc
                  ["id", `String id;
                   "capabilities", `List (List.map (fun name -> `String name) tools);
                   "profile",
                   (match selected_metadata with
                    | Some metadata -> (
                      match metadata.Model_profile.profile with
                      | Some name -> `String name
                      | None -> `Null)
                    | None -> `Null);
                   "thinking",
                   (match selected_metadata with
                    | Some metadata -> `String metadata.Model_profile.thinking
                    | None -> `String "off")])
              results)]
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
