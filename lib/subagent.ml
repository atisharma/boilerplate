let ( let* ) = Result.bind

let read_text path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> Ok (really_input_string channel (in_channel_length channel)))
  with Sys_error message -> Error message | End_of_file -> Error "unexpected end of file"

let write_text path text =
  try
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out channel)
      (fun () -> output_string channel text);
    Ok ()
  with Sys_error message -> Error message

let remove path = try Sys.remove path with Sys_error _ -> ()

let random_state = Random.State.make_self_init ()

let timeout_seconds () =
  match Sys.getenv_opt "OCAML_AGENT_SUBAGENT_TIMEOUT" with
  | None -> Ok 60
  | Some value -> (
    match int_of_string_opt value with
    | Some seconds when seconds > 0 -> Ok seconds
    | _ -> Error "OCAML_AGENT_SUBAGENT_TIMEOUT must be a positive integer")

let run_chat ~session_dir ~id ~provider_model ~models_path ~prompt =
  let* config = Model.load ~path:models_path ~provider_model in
  Store.with_run_lock ~session_dir ~id (fun () ->
      let* session = Store.read ~session_dir ~id in
      let* messages = Context.messages session in
      let user_message =
        { Context.role = "user"; content = `String prompt;
          tool_call_id = None; tool_name = None; tool_calls = []; details = None }
      in
      let* reply = Model.complete config ~messages:(messages @ [user_message]) in
      let* _ = Store.append_turn_unlocked ~session_dir ~id ~prompt ~reply in
      Ok reply)

let child_main session_dir id provider_model models_path prompt result_path error_path =
  try
    match Store.create ~session_dir ~id ~cwd:(Sys.getcwd ()) with
    | Error error ->
      let _ = write_text error_path error in
      exit 1
    | Ok _ -> (
      match run_chat ~session_dir ~id ~provider_model ~models_path ~prompt with
      | Ok reply ->
        let _ = write_text result_path reply in
        exit 0
      | Error error ->
        let _ = write_text error_path error in
        exit 1)
  with exn ->
    let _ = write_text error_path (Printexc.to_string exn) in
    exit 1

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

let run_child session_dir parent_id index provider_model models_path prompt =
  let id =
    Printf.sprintf "%s-sub-%d-%06x" parent_id index (Random.State.int random_state 0x1000000)
  in
  let result_path = Filename.temp_file "ocaml-agent-subagent-result" ".txt" in
  let error_path = Filename.temp_file "ocaml-agent-subagent-error" ".txt" in
  let pid = Unix.fork () in
  if pid = 0 then (
    ignore (Unix.setsid ());
    child_main session_dir id provider_model models_path prompt result_path error_path)
  else (pid, id, result_path, error_path)

let wait_child_result (pid, id, result_path, error_path) deadline =
  let result =
    match wait_child pid deadline with
    | Error error ->
      let detail =
        match read_text error_path with
        | Ok text -> String.trim text
        | Error _ -> ""
      in
      if detail = "" then Error error else Error (error ^ ": " ^ detail)
    | Ok () -> (
      match read_text result_path with
      | Ok reply -> Ok (id, reply)
      | Error error -> Error error)
  in
  remove result_path;
  remove error_path;
  result

let run_batch session_dir parent_id provider_model models_path tasks deadline =
  let children =
    List.mapi
      (fun index prompt ->
        run_child session_dir parent_id index provider_model models_path prompt)
      tasks
  in
  let first_error = ref None in
  let rec collect acc = function
    | [] -> (
      match !first_error with
      | Some error -> Error error
      | None -> Ok (List.rev acc))
    | child :: rest ->
      let next_acc =
        match wait_child_result child deadline with
        | Error error ->
          if !first_error = None then first_error := Some error;
          acc
        | Ok result -> result :: acc
      in
      collect next_acc rest
  in
  collect [] children

let rec run_batches session_dir parent_id provider_model models_path timeout tasks acc =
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
    let* deadline =
      let* timeout = timeout_seconds () in
      Ok (Unix.gettimeofday () +. float_of_int timeout)
    in
    let* results = run_batch session_dir parent_id provider_model models_path batch deadline in
    run_batches session_dir parent_id provider_model models_path timeout rest (results :: acc)

let execute ~session_dir ~parent_id ~provider_model ~models_path ~tasks =
  if tasks = [] then Error "subagent requires at least one task"
  else
    let* timeout = timeout_seconds () in
    let* results =
      run_batches session_dir parent_id provider_model models_path timeout tasks []
    in
    let output =
      results
      |> List.mapi (fun index (_, reply) -> Printf.sprintf "[Task %d]\n%s" (index + 1) reply)
      |> String.concat "\n\n"
    in
    Ok { Tool.stdout = output; stderr = ""; exit_code = 0 }
