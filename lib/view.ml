let ( let* ) = Result.bind

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with
  | Some (`String value) -> Some value
  | _ -> None

let message_text entry =
  match field "message" (Session.json entry) with
  | None -> Error "message entry has no message object"
  | Some message -> (
    let role =
      match Content.role message with
      | Some role -> role
      | None -> "unknown"
    in
    match Content.text message with
    | Error error -> Error error
    | Ok text -> Ok (Printf.sprintf "## %s\n\n%s\n" role text))

let provenance entry =
  let id = match entry.Session.id with Some id -> id | None -> "<no-id>" in
  let parent =
    match entry.Session.parent_id with
    | Some parent -> parent
    | None -> "null"
  in
  Printf.sprintf "<!-- entry %s parent %s -->\n" id parent

let render_entry entry =
  let prefix = provenance entry in
  match entry.Session.kind with
  | "message" -> (
    match message_text entry with
    | Error error -> Error error
    | Ok text -> Ok (prefix ^ text))
  | "compaction" ->
    let summary =
      match string_field "summary" (Session.json entry) with
      | Some summary -> summary
      | None -> "<no summary>"
    in
    Ok (prefix ^ Printf.sprintf "> Compaction: %s\n" summary)
  | "custom_message" -> (
    match field "display" (Session.json entry) with
    | Some (`Bool false) -> Ok ""
    | _ -> Ok (prefix ^ "> [custom_message entry]\n"))
  | kind -> Ok (prefix ^ Printf.sprintf "> [%s entry]\n" kind)

let rec render_entries acc = function
  | [] -> Ok (List.rev acc)
  | entry :: rest -> (
    match render_entry entry with
    | Error error -> Error error
    | Ok text -> render_entries (text :: acc) rest)

let render_markdown session =
  let* path = Session.active_path session in
  let* entries = render_entries [] path in
  let body = String.concat "\n" entries in
  Ok (Printf.sprintf "# Session %s\n\n%s" (Session.header_id session) body)

let render_context session =
  let* path = Session.context_entries session in
  let* entries = render_entries [] path in
  let body = String.concat "\n" entries in
  Ok (Printf.sprintf "# Context %s\n\n%s" (Session.header_id session) body)
