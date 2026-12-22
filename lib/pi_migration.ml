let ( let* ) = Result.bind

let errorf format = Printf.ksprintf (fun message -> Error message) format

let valid_id id =
  let length = String.length id in
  let rec check index =
    if index = length then true
    else
      match id.[index] with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' ->
        check (index + 1)
      | _ -> false
  in
  length > 0 && id <> "." && id <> ".." && check 0

type reference =
  | Compaction_reference of string
  | Rollback_reference of string
  | Context_edit_reference of string

type identified_entry = {
  source : Session.entry;
  effective_id : string;
}

let raw_of_entry (entry : Session.entry) = entry.raw.raw
let json_of_entry (entry : Session.entry) = entry.raw.json

let reference_of_entry (entry : Session.entry) =
  match entry.Session.kind with
  | "compaction" -> (
    match Util.field "firstKeptEntryId" (json_of_entry entry) with
    | Some (`String target) -> Ok (Some (Compaction_reference target))
    | _ -> Error "compaction entry requires string firstKeptEntryId")
  | "custom" ->
    if Util.string_field "customType" (json_of_entry entry)
       = Some "ocaml-agent.rollback"
    then
      match Util.field "data" (json_of_entry entry) with
      | Some (`Assoc data) -> (
        match List.assoc_opt "targetId" data with
        | Some (`String target) -> Ok (Some (Rollback_reference target))
        | _ -> Error "rollback entry requires string data.targetId")
      | _ -> Error "rollback entry requires object data"
    else Ok None
  | "context_edit" -> (
    match Util.field "targetId" (json_of_entry entry) with
    | Some (`String target) -> (
      match Util.field "replacement" (json_of_entry entry) with
      | None -> Error "context_edit entry requires replacement"
      | Some `Null -> Ok (Some (Context_edit_reference target))
      | Some (`Assoc fields) when List.mem_assoc "content" fields ->
        Ok (Some (Context_edit_reference target))
      | Some (`Assoc _) ->
        Error "context_edit replacement requires content"
      | Some _ ->
        Error "context_edit replacement must be null or an object with content")
    | _ -> Error "context_edit entry requires string targetId")
  | _ -> Ok None

let reference_label = function
  | Compaction_reference _ -> "compaction"
  | Rollback_reference _ -> "rollback"
  | Context_edit_reference _ -> "context_edit"

let reference_target = function
  | Compaction_reference target
  | Rollback_reference target
  | Context_edit_reference target -> target

let map_reference id_map reference =
  let target = reference_target reference in
  match reference with
  | Compaction_reference "" -> Ok ""
  | _ when target = "" ->
    Error (Printf.sprintf "%s reference has an empty target" (reference_label reference))
  | _ -> (
    match List.assoc_opt target id_map with
    | Some mapped -> Ok mapped
    | None ->
      Error
        (Printf.sprintf "%s reference %s does not name a source entry"
           (reference_label reference) target))

let set_field name value json =
  match json with
  | `Assoc fields ->
    let rec replace found = function
      | [] -> if found then [] else [name, value]
      | (key, _) :: rest when key = name ->
        (key, value) :: replace true rest
      | field :: rest -> field :: replace found rest
    in
    `Assoc (replace false fields)
  | _ -> json

let update_entry (entry : Session.entry) id parent_id reference target =
  let json = set_field "id" (`String id) (json_of_entry entry) in
  let json =
    set_field "parentId"
      (match parent_id with Some parent -> `String parent | None -> `Null)
      json
  in
  match reference with
  | None -> json
  | Some (Compaction_reference _) ->
    set_field "firstKeptEntryId" (`String target) json
  | Some (Rollback_reference _) -> (
    match Util.field "data" (json_of_entry entry) with
    | Some (`Assoc fields) ->
      let data = set_field "targetId" (`String target) (`Assoc fields) in
      set_field "data" data json
    | _ -> assert false)
  | Some (Context_edit_reference _) -> set_field "targetId" (`String target) json

let fresh_id position used =
  let base = Printf.sprintf "imported-%d" position in
  let rec candidate suffix =
    let id =
      if suffix = 1 then base
      else Printf.sprintf "%s-%d" base suffix
    in
    if List.mem id used then candidate (suffix + 1) else id
  in
  candidate 1

let assign_v1_ids ~new_id (session : Session.t) =
  let source_ids =
    session.header.id ::
    List.filter_map (fun (entry : Session.entry) -> entry.Session.id)
      session.entries
  in
  let used = new_id :: source_ids in
  let rec loop position used acc = function
    | [] -> Ok (List.rev acc)
    | (entry : Session.entry) :: rest ->
      let effective_id =
        match entry.Session.id with
        | Some id -> id
        | None -> fresh_id position used
      in
      let identified = { source = entry; effective_id } in
      loop (position + 1) (effective_id :: used) (identified :: acc) rest
  in
  loop 1 used [] session.entries

let identify_existing (session : Session.t) =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | (entry : Session.entry) :: rest -> (
      match entry.Session.id with
      | Some id -> loop ({ source = entry; effective_id = id } :: acc) rest
      | None -> Error "version 2 or 3 entry has no id")
  in
  loop [] session.entries

let check_destination new_id identified =
  if List.exists (fun entry -> entry.effective_id = new_id) identified then
    errorf "destination id %s collides with an entry id" new_id
  else Ok ()

let id_map identified =
  List.filter_map
    (fun entry ->
      match entry.source.Session.id with
      | Some original -> Some (original, entry.effective_id)
      | None -> None)
    identified

let validate_references identified =
  let references = id_map identified in
  let rec loop = function
    | [] -> Ok ()
    | entry :: rest -> (
      let* reference = reference_of_entry entry.source in
      match reference with
      | None -> loop rest
      | Some reference ->
        let* _ = map_reference references reference in
        loop rest)
  in
  loop identified

let find_entry id entries =
  List.find_opt (fun (entry : Session.entry) -> entry.Session.id = Some id) entries

let rec visit entries finished visiting (entry : Session.entry) =
  match entry.Session.id with
  | None -> Error "version 2 or 3 entry has no id"
  | Some id ->
    if List.mem id finished then Ok finished
    else if List.mem id visiting then
      Error (Printf.sprintf "entry parent cycle at %s" id)
    else
      let visiting = id :: visiting in
      match entry.Session.parent_id with
      | None -> Ok (id :: finished)
      | Some parent -> (
        match find_entry parent entries with
        | None -> Error (Printf.sprintf "missing parent entry %s" parent)
        | Some parent_entry ->
          let* finished = visit entries finished visiting parent_entry in
          Ok (id :: finished))

let validate_graph entries =
  let rec loop finished = function
    | [] -> Ok ()
    | (entry : Session.entry) :: rest ->
      let* finished = visit entries finished [] entry in
      loop finished rest
  in
  loop [] entries

let output_header session ~new_id ~parent_session ~timestamp ~fallback_cwd =
  let cwd =
    match session.Session.header.cwd with
    | Some cwd -> cwd
    | None -> fallback_cwd
  in
  Session.header_json ~id:new_id ~cwd ~timestamp ~parent_session ()

let convert_v1 ~id_map identified =
  let rec loop previous acc = function
    | [] -> Ok (String.concat "" (List.rev acc))
    | entry :: rest ->
      let parent_id =
        match previous with
        | None -> None
        | Some id -> Some id
      in
      let* reference = reference_of_entry entry.source in
      let* target =
        match reference with
        | None -> Ok ""
        | Some reference -> map_reference id_map reference
      in
      let json =
        update_entry entry.source entry.effective_id parent_id reference target
      in
      let line =
        if json = json_of_entry entry.source then raw_of_entry entry.source ^ "\n"
        else Jsonl.encode json
      in
      loop (Some entry.effective_id) (line :: acc) rest
  in
  loop None [] identified

let raw_body entries =
  String.concat ""
    (List.map (fun (entry : Session.entry) -> raw_of_entry entry ^ "\n") entries)

let convert ~new_id ~parent_session ~timestamp ~fallback_cwd values =
  if not (valid_id new_id) then errorf "invalid new session id %s" new_id
  else
    let* session = Session.parse_values values in
    let header = output_header session ~new_id ~parent_session ~timestamp ~fallback_cwd in
    match session.Session.header.version with
    | 1 -> (
      let* identified = assign_v1_ids ~new_id session in
      let* () = check_destination new_id identified in
      let* body = convert_v1 ~id_map:(id_map identified) identified in
      Ok (Jsonl.encode header ^ body))
    | 2 | 3 -> (
      let* identified = identify_existing session in
      let* () = check_destination new_id identified in
      let* () = validate_references identified in
      let* () = validate_graph session.entries in
      Ok (Jsonl.encode header ^ raw_body session.entries))
    | _ -> Error "unsupported session header version"
