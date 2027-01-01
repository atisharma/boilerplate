let ( let* ) = Result.bind

let max_message_bytes = 16 * 1024
let max_read_output_bytes = 1024 * 1024
let max_list_sessions = 50

let success ?(stderr = "") ?(truncated = false) stdout =
  Ok { Tool.stdout; stderr; exit_code = 0; truncated }

let required_string name arguments =
  match Util.field name arguments with
  | Some (`String value) -> Ok value
  | _ -> Error (name ^ " must be a string")

let optional_int name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`Int value) -> Ok (Some value)
  | _ -> Error (name ^ " must be an integer")

let execute_session_list ~session_dir _arguments =
  let* files, diagnostics = Session_source.session_files session_dir in
  let diagnostics = ref diagnostics in
  let files = Session_source.take max_list_sessions files in
  let entries file =
    match Store.read ~session_dir ~id:file.Session_source.id with
    | Ok session -> string_of_int (List.length session.Session.entries)
    | Error error ->
      diagnostics :=
        (Printf.sprintf "skipped session %s: %s" file.Session_source.id error)
        :: !diagnostics;
      "?"
  in
  let stdout =
    if files = [] then "No sessions found.\n"
    else
      String.concat ""
        (List.map
           (fun file ->
             Printf.sprintf "id=%s path=%s entries=%s\n"
               file.Session_source.id file.Session_source.name
               (entries file))
           files)
  in
  success stdout ~stderr:(Session_source.diagnostics_text !diagnostics)

let execute_session_search ~session_dir arguments =
  Session_index.search ~session_dir arguments

let read_session ~tail ~session_dir ~id ~entry_id ~offset ~limit =
  let* () =
    if not (Store.valid_id id) then Error "id is not a valid session id" else Ok ()
  in
  let* () =
    if entry_id <> None && (offset <> None || limit <> None)
    then Error "entry_id cannot be combined with offset or limit"
    else Ok ()
  in
  let* () =
    if tail && (entry_id <> None || offset <> None || limit <> None)
    then Error "tail cannot be combined with entry_id, offset, or limit"
    else Ok ()
  in
  let* offset =
    match offset with
    | Some value when value >= 0 -> Ok value
    | None -> Ok 0
    | Some _ -> Error "offset must be a non-negative integer"
  in
  let* limit =
    match limit with
    | None -> Ok 20
    | Some value when value >= 1 && value <= 50 -> Ok value
    | Some _ -> Error "limit must be an integer between 1 and 50"
  in
  let* () =
    let path = Store.session_path session_dir id in
    try
      let stats = Unix.lstat path in
      if stats.Unix.st_kind <> Unix.S_REG then Error "session is not a regular file"
      else Ok ()
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error (Session_source.unix_error operation argument error)
    | Sys_error message -> Error message
  in
  let* session = Store.read ~session_dir ~id in
  let indexed = List.mapi (fun index entry -> index, entry) session.Session.entries in
  let* selected =
    if tail then
      Ok
        (List.find_opt
           (fun (_, entry) -> entry.Session.kind = "message")
           (List.rev indexed)
         |> Option.to_list)
    else
      match entry_id with
      | Some target -> (
        match
          List.find_opt (fun (_, entry) -> entry.Session.id = Some target) indexed
        with
        | Some selected -> Ok [ selected ]
        | None -> Error (Printf.sprintf "entry %s not found" target))
      | None ->
        Ok
          (indexed
          |> List.filter (fun (index, _) -> index >= offset)
          |> Session_source.take limit)
  in
  let rendered = ref [] in
  let truncated = ref false in
  let hidden_report = session.Session.hidden_unicode in
  let rec render = function
    | [] -> Ok ()
    | (index, entry) :: rest -> (
      match Session_source.render_entry_with_report index entry with
      | Error error -> Error error
      | Ok (text, _) ->
        let text, entry_truncated = Session_source.truncate text max_message_bytes in
        truncated := !truncated || entry_truncated;
        rendered := text :: !rendered;
        render rest)
  in
  let* () = render selected in
  let total = List.length session.Session.entries in
  let body, range =
    match selected with
    | [] ->
      if tail then
        ( Printf.sprintf "No message entries; total raw entries: %d.\n" total,
          "none (tail)" )
      else
        ( Printf.sprintf "No entries at raw offset %d; total raw entries: %d.\n"
            offset total,
          Printf.sprintf "none (requested offset %d)" offset )
    | selected ->
      let first = fst (List.hd selected) in
      let last = fst (List.hd (List.rev selected)) in
      (String.concat "\n" (List.rev !rendered),
       Printf.sprintf "%d..%d" first last)
  in
  let text =
    Printf.sprintf "# Session %s\nRaw entry range: %s (total raw entries %d)\n\n%s"
      id range total body
  in
  let text, _ = Hidden_unicode.clean ~coordinate:"session-read" text in
  let stderr = Hidden_unicode.summary hidden_report in
  if String.length text > max_read_output_bytes then (
    let text, _ = Session_source.truncate text max_read_output_bytes in
    success text ~stderr ~truncated:true)
  else success text ~stderr ~truncated:!truncated

let execute_session_read ~session_dir arguments =
  let* id = required_string "id" arguments in
  let* entry_id =
    match Util.field "entry_id" arguments with
    | None -> Ok None
    | Some (`String value) -> Ok (Some value)
    | Some _ -> Error "entry_id must be a string"
  in
  let* tail =
    match Util.field "tail" arguments with
    | None -> Ok false
    | Some (`Bool value) -> Ok value
    | Some _ -> Error "tail must be a boolean"
  in
  let* offset = optional_int "offset" arguments in
  let* limit = optional_int "limit" arguments in
  read_session ~tail ~session_dir ~id ~entry_id ~offset ~limit
