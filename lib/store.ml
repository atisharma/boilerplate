let ( let* ) = Result.bind

(* RPC readers can run while a prompt worker appends. Serialize each individual
   read and append so a reader never observes a partially written JSONL line.
   This mutex does not make an unlocked read-validate-append sequence atomic;
   callers must hold the run lock for that exclusion. *)
let session_io_mutex = ref (Mutex.create ())

let reset_locks_after_fork () = session_io_mutex := Mutex.create ()

let errorf format = Printf.ksprintf (fun message -> Error message) format

type capability = {
  session_dir : string;
  session_path : string -> string;
  workspace_path : string -> string;
  create : id:string -> cwd:string -> (string, string) result;
  with_run_lock :
    id:string -> (unit -> (unit, string) result) -> (unit, string) result;
  read : id:string -> (Session.t, string) result;
  append_message :
    id:string -> role:string -> text:string -> (string, string) result;
  append_message_unlocked :
    id:string -> role:string -> text:string -> (string, string) result;
  append_message_content_unlocked :
    id:string -> role:string -> content:Yojson.Basic.t -> (string, string) result;
  append_message_with_thinking_unlocked :
    id:string -> role:string -> text:string -> thinking:string option ->
    (string, string) result;
  append_turn :
    id:string -> prompt:string -> reply:string -> (string * string, string) result;
  append_turn_unlocked :
    id:string -> prompt:string -> reply:string -> (string * string, string) result;
  append_turn_with_thinking_unlocked :
    id:string -> prompt:string -> reply:string -> thinking:string option ->
    (string * string, string) result;
  append_turn_content_unlocked :
    id:string -> prompt:Yojson.Basic.t -> reply:string -> (string * string, string) result;
  append_turn_content_with_thinking_unlocked :
    id:string -> prompt:Yojson.Basic.t -> reply:string -> thinking:string option ->
    (string * string, string) result;
  append_usage :
    id:string -> model_calls:int -> usage:Model.usage -> (string, string) result;
  append_usage_unlocked :
    id:string -> model_calls:int -> usage:Model.usage -> (string, string) result;
  append_usage_with_metadata :
    id:string -> model_calls:int -> usage:Model.usage ->
    metadata:Model_profile.metadata -> (string, string) result;
  append_usage_with_metadata_unlocked :
    id:string -> model_calls:int -> usage:Model.usage ->
    metadata:Model_profile.metadata -> (string, string) result;
  compact :
    id:string -> first_kept_entry_id:string -> summary:string -> (string, string) result;
  compact_unlocked :
    id:string -> first_kept_entry_id:string -> summary:string -> (string, string) result;
  compact_auto : id:string -> keep_user_turns:int -> (string, string) result;
  compact_auto_unlocked : id:string -> keep_user_turns:int -> (string, string) result;
  compact_auto_with_summary :
    id:string -> keep_user_turns:int -> summary:string -> (string, string) result;
  compact_auto_with_summary_unlocked :
    id:string -> keep_user_turns:int -> summary:string -> (string, string) result;
  rollback : id:string -> target_id:string -> (string, string) result;
  append_context_edit :
    id:string -> target_id:string -> replacement:Yojson.Basic.t -> (string, string) result;
  append_branch_summary : id:string -> summary:string -> (string, string) result;
  append_custom_message : id:string -> content:Yojson.Basic.t -> (string, string) result;
  append_todo :
    id:string -> todo_id:string -> text:string -> status:string -> sequence:int ->
    (string, string) result;
  append_todo_unlocked :
    id:string -> todo_id:string -> text:string -> status:string -> sequence:int ->
    (string, string) result;
  set_session_name : id:string -> name:string -> (string, string) result;
  append_tool_call :
    id:string -> text:string ->
    calls:(string * string * Yojson.Basic.t) list -> (string, string) result;
  append_tool_call_unlocked :
    id:string -> text:string ->
    calls:(string * string * Yojson.Basic.t) list -> (string, string) result;
  append_tool_call_with_thinking_unlocked :
    id:string -> text:string ->
    calls:(string * string * Yojson.Basic.t) list -> thinking:string option ->
    (string, string) result;
  append_tool_result :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> (string, string) result;
  append_tool_result_unlocked :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> (string, string) result;
  append_tool_result_with_details :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> details:Yojson.Basic.t option -> (string, string) result;
  append_tool_result_with_details_unlocked :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> details:Yojson.Basic.t option -> (string, string) result;
  fork : source_id:string -> entry_id:string -> new_id:string -> (string, string) result;
  import_pi : source_path:string -> new_id:string -> (string, string) result;
}

let valid_id id =
  let length = String.length id in
  let rec check index =
    if index = length then true
    else
      match id.[index] with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> check (index + 1)
      | _ -> false
  in
  length > 0 && id <> "." && id <> ".." && check 0

let session_path session_dir id = Filename.concat session_dir (id ^ ".jsonl")
let workspace_path session_dir id = Filename.concat session_dir (id ^ ".workspace")

let migrate_first_error =
  "version 1 sessions must be migrated with import-pi before mutation"

let ensure_mutable session =
  if Session.header_version session = 1 then Error migrate_first_error else Ok ()

let rec ensure_dir directory =
  let parent = Filename.dirname directory in
  let* () =
    if directory = "" || directory = "." || parent = directory then Ok ()
    else ensure_dir parent
  in
  try
    Unix.mkdir directory 0o755;
    Ok ()
  with
  | Unix.Unix_error (Unix.EEXIST, _, _) -> (
    try
      if (Unix.stat directory).Unix.st_kind = Unix.S_DIR then Ok ()
      else errorf "%s: mkdir: %s" directory (Unix.error_message Unix.ENOTDIR)
    with Unix.Unix_error (error, operation, argument) ->
      errorf "%s: %s %s: %s" directory operation argument (Unix.error_message error))
  | Unix.Unix_error (error, operation, argument) ->
    errorf "%s: %s %s: %s" directory operation argument (Unix.error_message error)
  | Sys_error message -> Error message

let ensure_session_dir ~session_dir = ensure_dir session_dir

let rec write_all fd bytes offset =
  if offset < Bytes.length bytes then
    try
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      if written = 0 then raise (Unix.Unix_error (Unix.EIO, "write", ""))
      else write_all fd bytes (offset + written)
    with Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd bytes offset

let rec fsync fd =
  try Unix.fsync fd with Unix.Unix_error (Unix.EINTR, _, _) -> fsync fd

let write_new_file ~times path text =
  let text = Hidden_unicode.strip text in
  let created = ref false in
  try
    let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL] 0o600 in
    created := true;
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        write_all fd (Bytes.of_string text) 0;
        Option.iter
          (fun (atime, mtime) -> Unix.utimes path atime mtime)
          times;
        fsync fd);
    Ok ()
  with
  | Unix.Unix_error (error, operation, argument) ->
    if !created then (try Sys.remove path with Sys_error _ -> ());
    errorf "%s: %s %s: %s" path operation argument (Unix.error_message error)
  | Sys_error message ->
    if !created then (try Sys.remove path with Sys_error _ -> ());
    Error message

let write_new_file_with_workspace ~times ~session_dir ~id ~path ~contents =
  match write_new_file ~times path contents with
  | Error error -> Error error
  | Ok () -> (
    match ensure_dir (workspace_path session_dir id) with
    | Ok () -> Ok path
    | Error error ->
      (try Sys.remove path with Sys_error _ -> ());
      Error error)

let append_file path text =
  let text = Hidden_unicode.strip text in
  try
    let mutex = !session_io_mutex in
    Mutex.lock mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock mutex)
      (fun () ->
        let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_APPEND] 0 in
        Fun.protect
          ~finally:(fun () -> Unix.close fd)
          (fun () ->
            write_all fd (Bytes.of_string text) 0;
            fsync fd));
    Ok ()
  with Unix.Unix_error (error, operation, argument) ->
    errorf "%s: %s %s: %s" path operation argument (Unix.error_message error)

let with_lock ?(blocking = true) ?busy path f =
  let lock_path = path ^ ".lock" in
  try
    let fd = Unix.openfile lock_path [Unix.O_RDWR; Unix.O_CREAT] 0o600 in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        let acquired =
          try
            Unix.lockf fd (if blocking then Unix.F_LOCK else Unix.F_TLOCK) 0;
            true
          with
          | Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) when not blocking ->
            false
        in
        if not acquired then (
          match busy with
          | Some message -> Error message
          | None -> errorf "%s is already locked" lock_path)
        else
          Fun.protect
            ~finally:(fun () -> Unix.lockf fd Unix.F_ULOCK 0)
            f)
  with Unix.Unix_error (error, operation, argument) ->
    errorf "%s: %s %s: %s" lock_path operation argument (Unix.error_message error)

let random_state = Random.State.make_self_init ()

let random_hex length =
  let byte_count = (length + 1) / 2 in
  let bytes = Bytes.init byte_count (fun _ -> Char.chr (Random.State.int random_state 256)) in
  let digits = "0123456789abcdef" in
  let hex =
    Bytes.init (byte_count * 2) (fun index ->
        let byte = Char.code (Bytes.get bytes (index / 2)) in
        if index mod 2 = 0 then digits.[byte lsr 4] else digits.[byte land 15])
    |> Bytes.to_string
  in
  String.sub hex 0 length

let entry_id () = random_hex 8

let timestamp () =
  let now = Unix.gettimeofday () in
  let seconds = int_of_float now in
  let microseconds = int_of_float ((now -. float_of_int seconds) *. 1_000_000.) in
  let time = Unix.gmtime (float_of_int seconds) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
    (time.tm_year + 1900) (time.tm_mon + 1) time.tm_mday time.tm_hour time.tm_min
    time.tm_sec (microseconds / 1000)

let unix_milliseconds () = int_of_float (Unix.gettimeofday () *. 1000.)

let fresh_entry_id_against used =
  let rec generate () =
    let id = entry_id () in
    if List.mem id used then generate () else id
  in
  generate ()

let fresh_entry_id session =
  let used =
    Session.header_id session ::
    List.filter_map (fun entry -> entry.Session.id) session.Session.entries
  in
  fresh_entry_id_against used

let session_header ~id ~cwd ~timestamp ?parent_session ?subagent ?subagent_config () =
  let* project = Project.of_env () in
  let* network = Network_policy.of_env () in
  let network = Network_policy.to_string network in
  match project with
  | None ->
    Ok
      (Session.header_json ~id ~cwd ~timestamp ?parent_session ~network ?subagent
         ?subagent_config ())
  | Some attachment ->
    Ok
      (Session.header_json ~id ~cwd ~timestamp ?parent_session ?subagent
         ?subagent_config ~project_dir:attachment.Project.directory
         ~project_read_only:attachment.Project.read_only ~network ())

let create_jsonl ~session_dir ~id ~cwd ?subagent ?subagent_config () =
  if not (valid_id id) then errorf "invalid session id %s" id
  else
    let* header =
      session_header ~id ~cwd ~timestamp:(timestamp ()) ?subagent ?subagent_config ()
    in
    let* () = ensure_dir session_dir in
    let path = session_path session_dir id in
    write_new_file_with_workspace ~times:None ~session_dir ~id ~path
      ~contents:(Jsonl.encode header)

let create_subagent_impl ~session_dir ~id ~cwd ~parent_id ~depth ?subagent_config () =
  if not (valid_id id) then errorf "invalid session id %s" id
  else if not (valid_id parent_id) then
    errorf "invalid subagent parent id %s" parent_id
  else if depth < 1 then errorf "invalid subagent depth %d" depth
  else
    let subagent : Session.subagent = { parent_id; depth } in
    create_jsonl ~session_dir ~id ~cwd ~subagent ?subagent_config ()

let create_subagent ~session_dir ~id ~cwd ~parent_id ~depth =
  create_subagent_impl ~session_dir ~id ~cwd ~parent_id ~depth ()

let create_subagent_with_config ~session_dir ~id ~cwd ~parent_id ~depth
    ~subagent_config =
  create_subagent_impl ~session_dir ~id ~cwd ~parent_id ~depth ~subagent_config ()

let with_run_lock_jsonl ~session_dir ~id f =
  if not (valid_id id) then errorf "invalid session id %s" id
  else
    let busy =
      Printf.sprintf
        "session %s is already active in another process; launch a new session with /new or a different --id"
        id
    in
    with_lock ~blocking:false ~busy (session_path session_dir id) f

let read_checked ~session_dir ~id =
  if not (valid_id id) then errorf "invalid session id %s" id
  else (
    let mutex = !session_io_mutex in
    Mutex.lock mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock mutex)
      (fun () ->
        let* session = Session.read_file (session_path session_dir id) in
        if Session.header_id session <> id then
          errorf "session header id %s does not match requested id %s"
            (Session.header_id session) id
        else Ok session))

let read_header ~session_dir ~id =
  if not (valid_id id) then errorf "invalid session id %s" id
  else (
    let mutex = !session_io_mutex in
    Mutex.lock mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock mutex)
      (fun () ->
        let* header = Session.read_header (session_path session_dir id) in
        if header.id <> id then
          errorf "session header id %s does not match requested id %s" header.id id
        else Ok header))

let read_jsonl ~session_dir ~id = read_checked ~session_dir ~id

let target_on_path active id =
  List.exists (fun entry -> entry.Session.id = Some id) active

(* [locked = false] takes the per-append lock; [locked = true] assumes the
   caller already holds the run lock. The mutex only protects each individual
   file read and append. *)
let append_with ?(locked = false) ~session_dir ~id ~validate make_json =
  if not (valid_id id) then errorf "invalid session id %s" id
  else
    let path = session_path session_dir id in
    let body () =
      let* session = read_checked ~session_dir ~id in
      let* () = ensure_mutable session in
      let* active = Session.active_path session in
      let* () = validate session active in
      let parent_id =
        match List.rev active with
        | [] -> None
        | entry :: _ -> entry.Session.id
      in
      let new_id = fresh_entry_id session in
      let* json = make_json session active new_id parent_id (timestamp ()) in
      let* () = append_file path (Jsonl.encode json) in
      Ok new_id
    in
    if locked then body () else with_lock path body

let append_message_content_impl ~thinking ~locked ~session_dir ~id ~role ~content =
  let thinking = match thinking with Some "" -> None | _ -> thinking in
  append_with ~locked ~session_dir ~id
    ~validate:(fun _ _ ->
      if not (List.mem role ["user"; "assistant"; "system"]) then
        errorf "unsupported message role %s" role
      else if role <> "assistant" && thinking <> None then
        Error "thinking is only supported on assistant messages"
      else
        match content with
        | `String _ | `List _ ->
          Result.map ignore (Image.validate_message_content ~role content)
        | _ -> Error "message content must be a string or an array")
    (fun _ _ new_id parent_id timestamp ->
      Ok
        (Session.message_content_json_with_thinking ~thinking ~id:new_id ~parent_id
           ~timestamp ~role ~content ~message_timestamp:(unix_milliseconds ())))

let append_message_impl ~thinking ~locked ~session_dir ~id ~role ~text =
  let content =
    if role = "assistant" then
      `List [`Assoc ["type", `String "text"; "text", `String text]]
    else `String text
  in
  append_message_content_impl ~thinking ~locked ~session_dir ~id ~role ~content

let append_turn_content_impl ~thinking ~locked ~session_dir ~id ~prompt ~reply =
  let thinking = match thinking with Some "" -> None | _ -> thinking in
  if not (valid_id id) then errorf "invalid session id %s" id
  else
    let* () =
      match prompt with
      | `String _ | `List _ ->
        Result.map ignore (Image.validate_message_content ~role:"user" prompt)
      | _ -> Error "message content must be a string or an array"
    in
    let path = session_path session_dir id in
    let body () =
      let* session = read_checked ~session_dir ~id in
      let* () = ensure_mutable session in
      let* active = Session.active_path session in
      let parent_id =
        match List.rev active with
        | [] -> None
        | entry :: _ -> entry.Session.id
      in
      let user_id = fresh_entry_id session in
      let rec fresh_assistant_id () =
        let candidate = fresh_entry_id session in
        if candidate = user_id then fresh_assistant_id () else candidate
      in
      let assistant_id = fresh_assistant_id () in
      let user_json =
        Session.message_content_json ~id:user_id ~parent_id ~timestamp:(timestamp ())
          ~role:"user" ~content:prompt ~message_timestamp:(unix_milliseconds ())
      in
      let assistant_json =
        Session.message_json_with_thinking ~thinking ~id:assistant_id
          ~parent_id:(Some user_id) ~timestamp:(timestamp ()) ~role:"assistant" ~text:reply
          ~message_timestamp:(unix_milliseconds ())
      in
      let* () =
        append_file path (Jsonl.encode user_json ^ Jsonl.encode assistant_json)
      in
      Ok (user_id, assistant_id)
    in
    if locked then body () else with_lock path body

let append_turn_impl ~thinking ~locked ~session_dir ~id ~prompt ~reply =
  append_turn_content_impl ~thinking ~locked ~session_dir ~id ~prompt:(`String prompt)
    ~reply

let append_message_jsonl ~session_dir ~id ~role ~text =
  append_message_impl ~thinking:None ~locked:false ~session_dir ~id ~role ~text

let append_message_unlocked_jsonl ~session_dir ~id ~role ~text =
  append_message_impl ~thinking:None ~locked:true ~session_dir ~id ~role ~text

let append_message_content_unlocked_jsonl ~session_dir ~id ~role ~content =
  append_message_content_impl ~thinking:None ~locked:true ~session_dir ~id ~role ~content

let append_message_with_thinking_unlocked_jsonl ~session_dir ~id ~role ~text ~thinking =
  append_message_impl ~thinking ~locked:true ~session_dir ~id ~role ~text

let append_usage_impl ~locked ~session_dir ~id ~model_calls ~usage =
  append_with ~locked ~session_dir ~id
    ~validate:(fun _ _ ->
      if model_calls < 0 then Error "model_calls must be non-negative" else Ok ())
    (fun _ _ new_id parent_id timestamp ->
      Ok
        (Session.usage_json ~id:new_id ~parent_id ~timestamp ~model_calls
           ~usage:(Model.usage_to_json usage)))

let append_usage_with_metadata_impl ~locked ~session_dir ~id ~model_calls ~usage ~metadata =
  append_with ~locked ~session_dir ~id
    ~validate:(fun _ _ ->
      if model_calls < 0 then Error "model_calls must be non-negative" else Ok ())
    (fun _ _ new_id parent_id timestamp ->
      Ok
        (Session.usage_json_with_metadata ~metadata ~id:new_id ~parent_id ~timestamp
           ~model_calls ~usage:(Model.usage_to_json usage)))

let append_usage_with_metadata_jsonl ~session_dir ~id ~model_calls ~usage ~metadata =
  append_usage_with_metadata_impl ~locked:false ~session_dir ~id ~model_calls ~usage
    ~metadata

let append_usage_with_metadata_unlocked_jsonl ~session_dir ~id ~model_calls ~usage
    ~metadata =
  append_usage_with_metadata_impl ~locked:true ~session_dir ~id ~model_calls ~usage
    ~metadata

let append_turn_jsonl ~session_dir ~id ~prompt ~reply =
  append_turn_impl ~thinking:None ~locked:false ~session_dir ~id ~prompt ~reply

let append_turn_unlocked_jsonl ~session_dir ~id ~prompt ~reply =
  append_turn_impl ~thinking:None ~locked:true ~session_dir ~id ~prompt ~reply

let append_turn_with_thinking_unlocked_jsonl ~session_dir ~id ~prompt ~reply ~thinking =
  append_turn_impl ~thinking ~locked:true ~session_dir ~id ~prompt ~reply

let append_turn_content_unlocked_jsonl ~session_dir ~id ~prompt ~reply =
  append_turn_content_impl ~thinking:None ~locked:true ~session_dir ~id ~prompt ~reply

let append_turn_content_with_thinking_unlocked_jsonl ~session_dir ~id ~prompt ~reply
    ~thinking =
  append_turn_content_impl ~thinking ~locked:true ~session_dir ~id ~prompt ~reply

let append_usage_jsonl ~session_dir ~id ~model_calls ~usage =
  append_usage_impl ~locked:false ~session_dir ~id ~model_calls ~usage

let append_usage_unlocked_jsonl ~session_dir ~id ~model_calls ~usage =
  append_usage_impl ~locked:true ~session_dir ~id ~model_calls ~usage

let compact_impl ~locked ~session_dir ~id ~first_kept_entry_id ~summary =
  append_with ~locked ~session_dir ~id
    ~validate:(fun _ active ->
      if first_kept_entry_id = "" then Error "compaction target is empty"
      else if summary = "" then Error "compaction summary is empty"
      else if target_on_path active first_kept_entry_id then Ok ()
      else errorf "compaction target %s is not on the active path" first_kept_entry_id)
    (fun _ _ new_id parent_id timestamp ->
      Ok
        (Session.compaction_json ~id:new_id ~parent_id ~timestamp ~summary
           ~first_kept_entry_id))

let compact_jsonl ~session_dir ~id ~first_kept_entry_id ~summary =
  compact_impl ~locked:false ~session_dir ~id ~first_kept_entry_id ~summary

let compact_unlocked_jsonl ~session_dir ~id ~first_kept_entry_id ~summary =
  compact_impl ~locked:true ~session_dir ~id ~first_kept_entry_id ~summary

let compact_auto_impl ~summary_override ~locked ~session_dir ~id ~keep_user_turns =
  append_with ~locked ~session_dir ~id
    ~validate:(fun _ _ ->
      if keep_user_turns < 0 then Error "keep_user_turns must be non-negative"
      else
        match summary_override with
        | Some summary when String.trim summary = "" ->
          Error "compaction summary is empty"
        | _ -> Ok ())
    (fun session _active new_id parent_id timestamp ->
      let* plan = Compaction.plan session ~keep_user_turns in
      let* summary =
        match summary_override with
        | None -> Ok plan.Compaction.summary
        | Some summary -> Compaction.with_open_todos session summary
      in
      if summary = "" then Error "compaction summary is empty"
      else
        Ok
          (Session.compaction_json ~id:new_id ~parent_id ~timestamp
             ~summary
             ~first_kept_entry_id:plan.Compaction.first_kept_entry_id))

let compact_auto_jsonl ~session_dir ~id ~keep_user_turns =
  compact_auto_impl ~summary_override:None ~locked:false ~session_dir ~id
    ~keep_user_turns

let compact_auto_unlocked_jsonl ~session_dir ~id ~keep_user_turns =
  compact_auto_impl ~summary_override:None ~locked:true ~session_dir ~id
    ~keep_user_turns

let compact_auto_with_summary_jsonl ~session_dir ~id ~keep_user_turns ~summary =
  compact_auto_impl ~summary_override:(Some summary) ~locked:false ~session_dir ~id
    ~keep_user_turns

let compact_auto_with_summary_unlocked_jsonl ~session_dir ~id ~keep_user_turns
    ~summary =
  compact_auto_impl ~summary_override:(Some summary) ~locked:true ~session_dir ~id
    ~keep_user_turns

let rollback_jsonl ~session_dir ~id ~target_id =
  append_with ~session_dir ~id
    ~validate:(fun _ active ->
      if target_id = "" then Error "rollback target is empty"
      else if target_on_path active target_id then Ok ()
      else errorf "rollback target %s is not on the active path" target_id)
    (fun _ _ new_id parent_id timestamp ->
      Ok (Session.rollback_json ~id:new_id ~parent_id ~timestamp ~target_id))

let validate_context_edit_replacement ~role ~custom replacement =
  match replacement with
  | `Null -> Ok ()
  | `Assoc fields -> (
    match List.assoc_opt "content" fields with
    | None -> Error "context_edit replacement has no content"
    | Some content ->
      if custom then Result.map ignore (Image.validate_custom_content content)
      else
        let* () =
          match content with
          | `String _ | `List _ -> Ok ()
          | _ -> Error "context_edit content must be a string or an array"
        in
        Result.map ignore (Image.validate_message_content ~role content))
  | _ -> Error "context_edit replacement must be an object or null"

let validate_context_edit_target active target_id replacement =
  let* selected = Session.selected_context active in
  match
    List.find_opt
      (fun entry -> entry.Session.id = Some target_id)
      selected
  with
  | None ->
    errorf "context_edit target %s does not exist in the selected context" target_id
  | Some target ->
    if target.Session.kind <> "message" && target.Session.kind <> "custom_message" then
      Error "context_edit target kind is not supported"
    else if target.Session.kind = "custom_message" then
      validate_context_edit_replacement ~role:"user" ~custom:true replacement
    else
      match Util.field "message" (Session.json target) with
      | Some message -> (
        match Util.string_field "role" message with
        | Some role -> validate_context_edit_replacement ~role ~custom:false replacement
        | None -> Error "context_edit target message has no role")
      | None -> Error "context_edit target message has no role"

let append_context_edit_jsonl ~session_dir ~id ~target_id ~replacement =
  append_with ~session_dir ~id
    ~validate:(fun _ active -> validate_context_edit_target active target_id replacement)
    (fun _ _ new_id parent_id timestamp ->
      Ok
        (Session.context_edit_json ~id:new_id ~parent_id ~timestamp ~target_id
           ~replacement))

let append_branch_summary_jsonl ~session_dir ~id ~summary =
  append_with ~session_dir ~id
    ~validate:(fun _ _ ->
      if summary = "" then errorf "branch summary is empty" else Ok ())
    (fun _ _ new_id parent_id timestamp ->
      Ok (Session.branch_summary_json ~id:new_id ~parent_id ~timestamp ~summary))

let append_custom_message_jsonl ~session_dir ~id ~content =
  append_with ~session_dir ~id
    ~validate:(fun _ _ ->
      Result.map ignore (Image.validate_custom_content content))
    (fun _ _ new_id parent_id timestamp ->
      Ok (Session.custom_message_json ~id:new_id ~parent_id ~timestamp ~content))

let append_todo_impl ~locked ~session_dir ~id ~todo_id ~text ~status ~sequence =
  append_with ~locked ~session_dir ~id
    ~validate:(fun _ _ ->
      let* () = Result.map ignore (Todo_core.validate_id todo_id) in
      let* () =
        match Todo_core.status_of_string status with
        | Error e -> Error e
        | Ok _ ->
          let* () = Result.map ignore (Todo_core.validate_text text) in
          Ok ()
      in
      if sequence < 0 then Error "sequence must be non-negative" else Ok ())
    (fun _ _ new_id parent_id timestamp ->
      Ok (Session.todo_json ~id:new_id ~parent_id ~timestamp ~todo_id ~text ~status
            ~sequence))

let append_todo_jsonl ~session_dir ~id ~todo_id ~text ~status ~sequence =
  append_todo_impl ~locked:false ~session_dir ~id ~todo_id ~text ~status ~sequence

let append_todo_unlocked_jsonl ~session_dir ~id ~todo_id ~text ~status ~sequence =
  append_todo_impl ~locked:true ~session_dir ~id ~todo_id ~text ~status ~sequence

let set_session_name_jsonl ~session_dir ~id ~name =
  let name = Session.normalize_name name in
  if String.contains name '\000' then Error "session name contains a NUL byte"
  else if String.length name > 256 then
    Error "session name exceeds 256 bytes"
  else
    append_with ~session_dir ~id ~validate:(fun _ _ -> Ok ())
      (fun _ _ new_id parent_id timestamp ->
        Ok (Session.session_info_json ~id:new_id ~parent_id ~timestamp ~name))

let validate_tool_calls calls =
  let rec loop seen = function
    | [] -> Ok ()
    | (id, name, _) :: rest ->
      if id = "" || name = "" then Error "tool call id and name must be non-empty"
      else if List.mem id seen then Error (Printf.sprintf "duplicate tool call id %s" id)
      else loop (id :: seen) rest
  in
  loop [] calls

let append_tool_call_impl ~thinking ~locked ~session_dir ~id ~text ~calls =
  let thinking = match thinking with Some "" -> None | _ -> thinking in
  append_with ~locked ~session_dir ~id ~validate:(fun _ _ -> validate_tool_calls calls)
    (fun _ _ new_id parent_id timestamp ->
      Ok
        (Session.tool_call_message_json_with_thinking ~thinking ~id:new_id ~parent_id
           ~timestamp ~text ~calls ~message_timestamp:(unix_milliseconds ())))

let append_tool_call_jsonl ~session_dir ~id ~text ~calls =
  append_tool_call_impl ~thinking:None ~locked:false ~session_dir ~id ~text ~calls

let append_tool_call_unlocked_jsonl ~session_dir ~id ~text ~calls =
  append_tool_call_impl ~thinking:None ~locked:true ~session_dir ~id ~text ~calls

let append_tool_call_with_thinking_unlocked_jsonl ~session_dir ~id ~text ~calls ~thinking =
  append_tool_call_impl ~thinking ~locked:true ~session_dir ~id ~text ~calls

let append_tool_result_impl ~locked ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error
    ~details =
  append_with ~locked ~session_dir ~id
    ~validate:(fun _ _ ->
      if tool_call_id = "" || tool_name = "" then
        Error "tool result id and name must be non-empty"
      else Ok ())
    (fun _ _ new_id parent_id timestamp ->
      Ok
        (Session.tool_result_json ~id:new_id ~parent_id ~timestamp ~tool_call_id ~tool_name
           ~text ~is_error ~message_timestamp:(unix_milliseconds ()) ~details))

let append_tool_result_with_details_jsonl ~session_dir ~id ~tool_call_id ~tool_name ~text
    ~is_error ~details =
  append_tool_result_impl ~locked:false ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error
    ~details

let append_tool_result_with_details_unlocked_jsonl ~session_dir ~id ~tool_call_id ~tool_name
    ~text ~is_error ~details =
  append_tool_result_impl ~locked:true ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error
    ~details

let append_tool_result_jsonl ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error =
  append_tool_result_with_details_jsonl ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error
    ~details:None

let append_tool_result_unlocked_jsonl ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error =
  append_tool_result_with_details_unlocked_jsonl ~session_dir ~id ~tool_call_id ~tool_name ~text
    ~is_error ~details:None

let copy_lines lines = String.concat "" (List.map (fun line -> line ^ "\n") lines)

let source_cwd session =
  match Session.cwd session with
  | Some cwd -> cwd
  | None -> Sys.getcwd ()

let path_exists path =
  try
    ignore (Unix.lstat path);
    Ok true
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok false
  | Unix.Unix_error (error, operation, argument) ->
    errorf "%s: %s %s: %s" path operation argument (Unix.error_message error)
  | Sys_error message -> Error message

let canonical_path path =
  try Ok (Unix.realpath path) with
  | Unix.Unix_error (error, operation, argument) ->
    errorf "%s: %s %s: %s" path operation argument (Unix.error_message error)
  | Sys_error message -> Error message

let canonical_intended_path path =
  let* exists = path_exists path in
  if exists then canonical_path path
  else
    try
      let parent = Unix.realpath (Filename.dirname path) in
      Ok (Filename.concat parent (Filename.basename path))
    with
    | Unix.Unix_error (error, operation, argument) ->
      errorf "%s: %s %s: %s" path operation argument (Unix.error_message error)
    | Sys_error message -> Error message

let reject_existing_destination path =
  let* exists = path_exists path in
  if exists then errorf "%s: File exists" path else Ok ()

let check_distinct_paths ~source_path ~new_path ~overlap_message =
  let* source = canonical_path source_path in
  let* destination = canonical_intended_path new_path in
  if source = destination then Error overlap_message else Ok ()

let check_destination_id new_id entries =
  if List.exists (fun entry -> entry.Session.id = Some new_id) entries then
    errorf "destination id %s collides with an entry id" new_id
  else Ok ()

let json_value json =
  { Jsonl.json = json; raw = Jsonl.encode json; line = 1; offset = 0 }

let with_resume_source ~session_dir ~parent_id ~resume_from f =
  if not (valid_id parent_id) then
    errorf "invalid subagent parent id %s" parent_id
  else if not (valid_id resume_from) then
    errorf "invalid resume session id %s" resume_from
  else
    let source_path = session_path session_dir resume_from in
    with_lock ~blocking:false
      ~busy:(Printf.sprintf "subagent session %s is active" resume_from)
      source_path (fun () ->
        let* source = read_checked ~session_dir ~id:resume_from in
        let* () = ensure_mutable source in
        let* () =
          match Session.subagent source with
          | Some marker when marker.Session.parent_id = parent_id -> Ok ()
          | _ -> errorf "unknown subagent child %s" resume_from
        in
        f source)

let validate_resume_subagent ~session_dir ~parent_id ~resume_from =
  with_resume_source ~session_dir ~parent_id ~resume_from (fun _ -> Ok ())

let resume_subagent_impl ~session_dir ~id ~cwd ~parent_id ~depth ~resume_from
    ?subagent_config () =
  if not (valid_id id) then errorf "invalid session id %s" id
  else if not (valid_id parent_id) then
    errorf "invalid subagent parent id %s" parent_id
  else if depth < 1 then errorf "invalid subagent depth %d" depth
  else if not (valid_id resume_from) then
    errorf "invalid resume session id %s" resume_from
  else if id = resume_from then
    errorf "resume source and destination must differ"
  else
    with_resume_source ~session_dir ~parent_id ~resume_from (fun source ->
        let new_path = session_path session_dir id in
        let* () = reject_existing_destination new_path in
        let* () = ensure_dir session_dir in
        let* () = check_destination_id id source.Session.entries in
        let subagent : Session.subagent = { parent_id; depth } in
        let subagent_config =
          match subagent_config with
          | Some config -> Some config
          | None -> Session.subagent_config source
        in
        let* header =
          session_header ~id ~cwd ~timestamp:(timestamp ()) ~subagent ?subagent_config ()
        in
        let entries =
          List.filter (fun entry -> entry.Session.kind <> "usage")
            source.Session.entries
        in
        let* _ =
          Session.parse_values
            (json_value header :: List.map (fun entry -> entry.Session.raw) entries)
        in
        let contents =
          Jsonl.encode header ^ copy_lines (List.map Session.raw_line entries)
        in
        write_new_file_with_workspace ~times:None ~session_dir ~id ~path:new_path
          ~contents)

let resume_subagent ~session_dir ~id ~cwd ~parent_id ~depth ~resume_from =
  resume_subagent_impl ~session_dir ~id ~cwd ~parent_id ~depth ~resume_from ()

let resume_subagent_with_config ~session_dir ~id ~cwd ~parent_id ~depth ~resume_from
    ~subagent_config =
  resume_subagent_impl ~session_dir ~id ~cwd ~parent_id ~depth ~resume_from
    ~subagent_config ()

let resume_subagent_config ~session_dir ~parent_id ~resume_from =
  with_resume_source ~session_dir ~parent_id ~resume_from (fun source ->
      Ok (Session.subagent_config source))

let fork_jsonl ~session_dir ~source_id ~entry_id ~new_id =
  if not (valid_id source_id) then errorf "invalid source session id %s" source_id
  else
    let source_path = session_path session_dir source_id in
    with_lock source_path (fun () ->
        let* source = read_checked ~session_dir ~id:source_id in
        let* () = ensure_mutable source in
        if not (valid_id new_id) then errorf "invalid new session id %s" new_id
        else if source.Session.entries = [] then Error "cannot fork an empty session"
        else
          let new_path = session_path session_dir new_id in
          let* () = reject_existing_destination new_path in
          let* () = ensure_dir session_dir in
          let* () =
            check_distinct_paths ~source_path ~new_path
              ~overlap_message:"refusing to overwrite the source session"
          in
          let* path = Session.path_to source entry_id in
          if path = [] then Error "cannot fork an empty session"
          else
            let* () = check_destination_id new_id path in
            let* header =
              session_header ~id:new_id ~cwd:(source_cwd source)
                ~timestamp:(timestamp ()) ~parent_session:source_path ()
            in
            let candidate_values =
              json_value header :: List.map (fun entry -> entry.Session.raw) path
            in
            let* candidate = Session.parse_values candidate_values in
            let* active = Session.active_path candidate in
            let leaf_id =
              match List.rev active with
              | [] -> None
              | entry :: _ -> entry.Session.id
            in
            let marker_line =
              if leaf_id = Some entry_id then ""
              else
                let used =
                  new_id ::
                  List.filter_map (fun entry -> entry.Session.id) path
                in
                let marker_id = fresh_entry_id_against used in
                let marker =
                  Session.rollback_json ~id:marker_id ~parent_id:(Some entry_id)
                    ~timestamp:(timestamp ()) ~target_id:entry_id
                in
                Jsonl.encode marker
            in
            let contents =
              Jsonl.encode header ^ copy_lines (List.map Session.raw_line path)
              ^ marker_line
            in
            write_new_file_with_workspace ~times:None ~session_dir ~id:new_id
              ~path:new_path ~contents)

let file_signature path =
  try
    let stat = Unix.stat path in
    Ok
      ((stat.Unix.st_dev, stat.st_ino, stat.st_size, stat.st_mtime, stat.st_ctime),
       stat)
  with Unix.Unix_error (error, operation, argument) ->
    errorf "%s: %s %s: %s" path operation argument (Unix.error_message error)

let import_header_timestamp values =
  match values with
  | [] -> timestamp ()
  | header :: _ -> (
    match Util.field "timestamp" header.Jsonl.json with
    | Some (`String value) when value <> "" -> value
    | _ -> timestamp ())

let import_pi_jsonl ~session_dir ~source_path ~new_id =
  if not (valid_id new_id) then errorf "invalid new session id %s" new_id
  else
    let* (before, source_stat) = file_signature source_path in
    let new_path = session_path session_dir new_id in
    if new_path = source_path then Error "refusing to overwrite the pi input"
    else
      let* values = Jsonl.parse_file source_path in
      let header_timestamp = import_header_timestamp values in
      let* contents =
        Pi_migration.convert ~new_id ~parent_session:source_path
          ~timestamp:header_timestamp ~fallback_cwd:(Sys.getcwd ()) values
      in
      let* (after_conversion, _) = file_signature source_path in
      if before <> after_conversion then
        Error "pi input changed while it was being imported"
      else
        let* () = ensure_dir session_dir in
        let* () =
          check_distinct_paths ~source_path ~new_path
            ~overlap_message:"refusing to overwrite the pi input"
        in
        let* () = reject_existing_destination new_path in
        let* (current, _) = file_signature source_path in
        if before <> current then Error "pi input changed before the import write"
        else
          write_new_file_with_workspace
            ~times:
              (Some (source_stat.Unix.st_atime, source_stat.Unix.st_mtime))
            ~session_dir ~id:new_id ~path:new_path ~contents

(* Record fields cannot be polymorphic; this wrapper preserves arbitrary callback
   results. *)
let with_capability_run_lock capability ~id f =
  let result = ref None in
  match capability.with_run_lock ~id (fun () ->
      let value = f () in
      result := Some value;
      Ok ()) with
  | Error error -> Error error
  | Ok () -> (
      match !result with
      | Some value -> value
      | None -> Error "run lock did not invoke callback")

let jsonl ~session_dir =
  { session_dir;
    session_path = session_path session_dir;
    workspace_path = workspace_path session_dir;
    create = (fun ~id ~cwd -> create_jsonl ~session_dir ~id ~cwd ());
    with_run_lock = with_run_lock_jsonl ~session_dir;
    read = read_jsonl ~session_dir;
    append_message = append_message_jsonl ~session_dir;
    append_message_unlocked = append_message_unlocked_jsonl ~session_dir;
    append_message_content_unlocked = append_message_content_unlocked_jsonl ~session_dir;
    append_message_with_thinking_unlocked =
      append_message_with_thinking_unlocked_jsonl ~session_dir;
    append_turn = append_turn_jsonl ~session_dir;
    append_turn_unlocked = append_turn_unlocked_jsonl ~session_dir;
    append_turn_with_thinking_unlocked =
      append_turn_with_thinking_unlocked_jsonl ~session_dir;
    append_turn_content_unlocked = append_turn_content_unlocked_jsonl ~session_dir;
    append_turn_content_with_thinking_unlocked =
      append_turn_content_with_thinking_unlocked_jsonl ~session_dir;
    append_usage = append_usage_jsonl ~session_dir;
    append_usage_unlocked = append_usage_unlocked_jsonl ~session_dir;
    append_usage_with_metadata = append_usage_with_metadata_jsonl ~session_dir;
    append_usage_with_metadata_unlocked =
      append_usage_with_metadata_unlocked_jsonl ~session_dir;
    compact = compact_jsonl ~session_dir;
    compact_unlocked = compact_unlocked_jsonl ~session_dir;
    compact_auto = compact_auto_jsonl ~session_dir;
    compact_auto_unlocked = compact_auto_unlocked_jsonl ~session_dir;
    compact_auto_with_summary = compact_auto_with_summary_jsonl ~session_dir;
    compact_auto_with_summary_unlocked =
      compact_auto_with_summary_unlocked_jsonl ~session_dir;
    rollback = rollback_jsonl ~session_dir;
    append_context_edit = append_context_edit_jsonl ~session_dir;
    append_branch_summary = append_branch_summary_jsonl ~session_dir;
    append_custom_message = append_custom_message_jsonl ~session_dir;
    append_todo = append_todo_jsonl ~session_dir;
    append_todo_unlocked = append_todo_unlocked_jsonl ~session_dir;
    set_session_name = set_session_name_jsonl ~session_dir;
    append_tool_call = append_tool_call_jsonl ~session_dir;
    append_tool_call_unlocked = append_tool_call_unlocked_jsonl ~session_dir;
    append_tool_call_with_thinking_unlocked =
      append_tool_call_with_thinking_unlocked_jsonl ~session_dir;
    append_tool_result = append_tool_result_jsonl ~session_dir;
    append_tool_result_unlocked = append_tool_result_unlocked_jsonl ~session_dir;
    append_tool_result_with_details = append_tool_result_with_details_jsonl ~session_dir;
    append_tool_result_with_details_unlocked =
      append_tool_result_with_details_unlocked_jsonl ~session_dir;
    fork = fork_jsonl ~session_dir;
    import_pi = import_pi_jsonl ~session_dir;
  }

let session_path session_dir id = (jsonl ~session_dir).session_path id
let workspace_path session_dir id = (jsonl ~session_dir).workspace_path id

let create ~session_dir ~id ~cwd = (jsonl ~session_dir).create ~id ~cwd

let with_run_lock ~session_dir ~id f =
  with_capability_run_lock (jsonl ~session_dir) ~id f

let read ~session_dir ~id = (jsonl ~session_dir).read ~id

let append_message ~session_dir ~id ~role ~text =
  (jsonl ~session_dir).append_message ~id ~role ~text

let append_message_unlocked ~session_dir ~id ~role ~text =
  (jsonl ~session_dir).append_message_unlocked ~id ~role ~text

let append_message_content_unlocked ~session_dir ~id ~role ~content =
  (jsonl ~session_dir).append_message_content_unlocked ~id ~role ~content

let append_message_with_thinking_unlocked ~session_dir ~id ~role ~text ~thinking =
  (jsonl ~session_dir).append_message_with_thinking_unlocked ~id ~role ~text ~thinking

let append_turn ~session_dir ~id ~prompt ~reply =
  (jsonl ~session_dir).append_turn ~id ~prompt ~reply

let append_turn_unlocked ~session_dir ~id ~prompt ~reply =
  (jsonl ~session_dir).append_turn_unlocked ~id ~prompt ~reply

let append_turn_content_unlocked ~session_dir ~id ~prompt ~reply =
  (jsonl ~session_dir).append_turn_content_unlocked ~id ~prompt ~reply

let append_turn_content_with_thinking_unlocked ~session_dir ~id ~prompt ~reply ~thinking =
  (jsonl ~session_dir).append_turn_content_with_thinking_unlocked ~id ~prompt ~reply
    ~thinking

let append_turn_with_thinking_unlocked ~session_dir ~id ~prompt ~reply ~thinking =
  (jsonl ~session_dir).append_turn_with_thinking_unlocked ~id ~prompt ~reply ~thinking

let append_usage ~session_dir ~id ~model_calls ~usage =
  (jsonl ~session_dir).append_usage ~id ~model_calls ~usage

let append_usage_unlocked ~session_dir ~id ~model_calls ~usage =
  (jsonl ~session_dir).append_usage_unlocked ~id ~model_calls ~usage

let append_usage_with_metadata ~session_dir ~id ~model_calls ~usage ~metadata =
  (jsonl ~session_dir).append_usage_with_metadata ~id ~model_calls ~usage ~metadata

let append_usage_with_metadata_unlocked ~session_dir ~id ~model_calls ~usage ~metadata =
  (jsonl ~session_dir).append_usage_with_metadata_unlocked ~id ~model_calls ~usage
    ~metadata

let compact ~session_dir ~id ~first_kept_entry_id ~summary =
  (jsonl ~session_dir).compact ~id ~first_kept_entry_id ~summary

let compact_unlocked ~session_dir ~id ~first_kept_entry_id ~summary =
  (jsonl ~session_dir).compact_unlocked ~id ~first_kept_entry_id ~summary

let compact_auto ~session_dir ~id ~keep_user_turns =
  (jsonl ~session_dir).compact_auto ~id ~keep_user_turns

let compact_auto_unlocked ~session_dir ~id ~keep_user_turns =
  (jsonl ~session_dir).compact_auto_unlocked ~id ~keep_user_turns

let compact_auto_with_summary ~session_dir ~id ~keep_user_turns ~summary =
  (jsonl ~session_dir).compact_auto_with_summary ~id ~keep_user_turns ~summary

let compact_auto_with_summary_unlocked ~session_dir ~id ~keep_user_turns ~summary =
  (jsonl ~session_dir).compact_auto_with_summary_unlocked ~id ~keep_user_turns
    ~summary

let rollback ~session_dir ~id ~target_id =
  (jsonl ~session_dir).rollback ~id ~target_id

let append_context_edit ~session_dir ~id ~target_id ~replacement =
  (jsonl ~session_dir).append_context_edit ~id ~target_id ~replacement

let append_branch_summary ~session_dir ~id ~summary =
  (jsonl ~session_dir).append_branch_summary ~id ~summary

let append_custom_message ~session_dir ~id ~content =
  (jsonl ~session_dir).append_custom_message ~id ~content

let append_todo ~session_dir ~id ~todo_id ~text ~status ~sequence =
  (jsonl ~session_dir).append_todo ~id ~todo_id ~text ~status ~sequence

let append_todo_unlocked ~session_dir ~id ~todo_id ~text ~status ~sequence =
  (jsonl ~session_dir).append_todo_unlocked ~id ~todo_id ~text ~status ~sequence

let set_session_name ~session_dir ~id ~name =
  (jsonl ~session_dir).set_session_name ~id ~name

let append_tool_call ~session_dir ~id ~text ~calls =
  (jsonl ~session_dir).append_tool_call ~id ~text ~calls

let append_tool_call_unlocked ~session_dir ~id ~text ~calls =
  (jsonl ~session_dir).append_tool_call_unlocked ~id ~text ~calls

let append_tool_call_with_thinking_unlocked ~session_dir ~id ~text ~calls ~thinking =
  (jsonl ~session_dir).append_tool_call_with_thinking_unlocked ~id ~text ~calls
    ~thinking

let append_tool_result ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error =
  (jsonl ~session_dir).append_tool_result ~id ~tool_call_id ~tool_name ~text ~is_error

let append_tool_result_unlocked ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error =
  (jsonl ~session_dir).append_tool_result_unlocked ~id ~tool_call_id ~tool_name ~text
    ~is_error

let append_tool_result_with_details ~session_dir ~id ~tool_call_id ~tool_name ~text ~is_error
    ~details =
  (jsonl ~session_dir).append_tool_result_with_details ~id ~tool_call_id ~tool_name ~text
    ~is_error ~details

let append_tool_result_with_details_unlocked ~session_dir ~id ~tool_call_id ~tool_name ~text
    ~is_error ~details =
  (jsonl ~session_dir).append_tool_result_with_details_unlocked ~id ~tool_call_id ~tool_name
    ~text ~is_error ~details

let fork ~session_dir ~source_id ~entry_id ~new_id =
  (jsonl ~session_dir).fork ~source_id ~entry_id ~new_id

let import_pi ~session_dir ~source_path ~new_id =
  (jsonl ~session_dir).import_pi ~source_path ~new_id
