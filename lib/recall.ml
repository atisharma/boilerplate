let ( let* ) = Result.bind

let max_file_bytes = 1024 * 1024
let max_total_bytes = 16 * 1024 * 1024
let max_files = 100
let max_candidates = 500
let max_snippet_bytes = 240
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

let unix_error operation argument error =
  Printf.sprintf "%s %s: %s" operation argument (Unix.error_message error)

let canonical_directory path =
  try
    let resolved = Unix.realpath path in
    if (Unix.lstat resolved).Unix.st_kind = Unix.S_DIR then Ok resolved
    else Error (path ^ " is not a directory")
  with
  | Unix.Unix_error (error, operation, argument) ->
    Error (path ^ ": " ^ unix_error operation argument error)
  | Sys_error message -> Error message

let path_within root path =
  root = "/"
  || path = root
  ||
  let prefix = root ^ "/" in
  let length = String.length prefix in
  String.length path >= length && String.sub path 0 length = prefix

let hidden name = name <> "" && name.[0] = '.'

let take count values =
  let rec loop count acc = function
    | [] -> List.rev acc
    | _ when count = 0 -> List.rev acc
    | value :: rest -> loop (count - 1) (value :: acc) rest
  in
  loop count [] values

let diagnostics_text diagnostics =
  match List.rev diagnostics with
  | [] -> ""
  | items -> String.concat "\n" items ^ "\n"

type session_file = {
  id : string;
  name : string;
  mtime : float;
}

let session_files session_dir =
  let* root = canonical_directory session_dir in
  let diagnostics = ref [] in
  let files = ref [] in
  let* names =
    try Ok (Array.to_list (Sys.readdir root) |> List.sort String.compare) with
    | Sys_error message -> Error message
  in
  List.iter
    (fun name ->
      if not (hidden name) && Filename.check_suffix name ".jsonl" then (
        let id = Filename.chop_suffix name ".jsonl" in
        let path = Filename.concat root name in
        if not (Store.valid_id id) then
          diagnostics := (name ^ ": invalid session id") :: !diagnostics
        else
          try
            let stats = Unix.lstat path in
            if stats.Unix.st_kind <> Unix.S_REG then
              diagnostics := (name ^ ": not a regular file") :: !diagnostics
            else
              let resolved = Unix.realpath path in
              if not (path_within root resolved) then
                diagnostics := (name ^ ": path escapes the session directory") :: !diagnostics
              else
                let resolved_stats = Unix.stat resolved in
                files :=
                  { id; name; mtime = resolved_stats.Unix.st_mtime }
                  :: !files
          with
          | Unix.Unix_error (error, operation, argument) ->
            diagnostics :=
              (name ^ ": " ^ unix_error operation argument error) :: !diagnostics
          | Sys_error message ->
            diagnostics := (name ^ ": " ^ message) :: !diagnostics)
    )
    names;
  let files =
    List.sort
      (fun left right ->
        let by_mtime = compare right.mtime left.mtime in
        if by_mtime <> 0 then by_mtime else String.compare left.name right.name)
      !files
  in
  Ok (files, !diagnostics)

let workspace_directories session_dir =
  let* root = canonical_directory session_dir in
  let diagnostics = ref [] in
  let directories = ref [] in
  let* names =
    try Ok (Array.to_list (Sys.readdir root) |> List.sort String.compare) with
    | Sys_error message -> Error message
  in
  List.iter
    (fun name ->
      if not (hidden name) && Filename.check_suffix name ".workspace" then (
        let id = Filename.chop_suffix name ".workspace" in
        let path = Filename.concat root name in
        if not (Store.valid_id id) then
          diagnostics := (name ^ ": invalid workspace id") :: !diagnostics
        else
          try
            let stats = Unix.lstat path in
            if stats.Unix.st_kind <> Unix.S_DIR then
              diagnostics := (name ^ ": not a directory") :: !diagnostics
            else
              let resolved = Unix.realpath path in
              if not (path_within root resolved)
                 || Filename.dirname resolved <> root
              then
                diagnostics :=
                  (name ^ ": workspace escapes the session directory") :: !diagnostics
              else directories := (id, resolved) :: !directories
          with
          | Unix.Unix_error (error, operation, argument) ->
            diagnostics :=
              (name ^ ": " ^ unix_error operation argument error) :: !diagnostics
          | Sys_error message ->
            diagnostics := (name ^ ": " ^ message) :: !diagnostics)
    )
    names;
  Ok (List.rev !directories, !diagnostics)

let execute_session_list ~session_dir _arguments =
  let* files, diagnostics = session_files session_dir in
  let diagnostics = ref diagnostics in
  let files = take max_list_sessions files in
  let entries file =
    match Store.read ~session_dir ~id:file.id with
    | Ok session -> string_of_int (List.length session.Session.entries)
    | Error error ->
      diagnostics :=
        (Printf.sprintf "skipped session %s: %s" file.id error) :: !diagnostics;
      "?"
  in
  let stdout =
    if files = [] then "No sessions found.\n"
    else
      String.concat ""
        (List.map
           (fun file ->
             Printf.sprintf "id=%s path=%s entries=%s\n" file.id file.name
               (entries file))
           files)
  in
  success stdout ~stderr:(diagnostics_text !diagnostics)

let rec safe_cut text index =
  if index <= 0 then 0
  else if index >= String.length text then String.length text
  else
    let code = Char.code text.[index] in
    if code land 0xc0 = 0x80 then safe_cut text (index - 1) else index

let truncate text limit =
  if String.length text <= limit then text, false
  else
    let marker = "\n[output truncated]" in
    let cut = safe_cut text (limit - String.length marker) in
    String.sub text 0 cut ^ marker, true

let is_binary text =
  let rec loop index =
    if index = String.length text then false
    else
      let character = text.[index] in
      let code = Char.code character in
      (code < 32 && character <> '\n' && character <> '\r' && character <> '\t')
      || loop (index + 1)
  in
  loop 0

let whitespace character =
  match character with
  | ' ' | '\t' | '\n' | '\r' | '\011' | '\012' -> true
  | _ -> false

let query_terms query =
  let length = String.length query in
  let rec skip index =
    if index < length && whitespace query.[index] then skip (index + 1)
    else index
  in
  let rec finish index =
    if index < length && not (whitespace query.[index]) then finish (index + 1)
    else index
  in
  let rec loop index acc =
    let start = skip index in
    if start = length then List.rev acc
    else
      let stop = finish start in
      let term = String.lowercase_ascii (String.sub query start (stop - start)) in
      loop stop (term :: acc)
  in
  loop 0 []

let normalize_search_text text =
  String.map (fun character -> if whitespace character then ' ' else character) text

let literal_score_lower text query =
  let rec loop offset score =
    if offset + String.length query > String.length text then score
    else if String.sub text offset (String.length query) = query then
      loop (offset + String.length query) (score + 1)
    else loop (offset + 1) score
  in
  if query = "" then 0 else loop 0 0

let score_terms text terms =
  let text = String.lowercase_ascii text in
  List.fold_left
    (fun score term -> score + literal_score_lower text term)
    0 terms

let find_lower text query =
  let rec loop offset =
    if offset + String.length query > String.length text then None
    else if String.sub text offset (String.length query) = query then Some offset
    else loop (offset + 1)
  in
  if query = "" then Some 0 else loop 0

let rec utf8_forward text index =
  if index >= String.length text then String.length text
  else if Char.code text.[index] land 0xc0 = 0x80 then utf8_forward text (index + 1)
  else index

let snippet_around text terms =
  let text = String.trim text in
  if String.length text <= max_snippet_bytes then text
  else
    let lower = String.lowercase_ascii text in
    let best_term, _ =
      List.fold_left
        (fun (best, best_score) term ->
          let score = literal_score_lower lower term in
          if score > best_score then term, score else best, best_score)
        ("", 0) terms
    in
    let anchor =
      match find_lower lower best_term with Some position -> position | None -> 0
    in
    (* Leave room for ellipses on both sides while keeping the snippet bounded. *)
    let window = max_snippet_bytes - 6 in
    let length = String.length text in
    let desired = anchor - (window / 2) in
    let start = max 0 (min desired (length - window)) |> utf8_forward text in
    let finish = safe_cut text (min length (start + window)) in
    let piece = String.sub text start (finish - start) in
    (if start > 0 then "..." else "") ^ piece
    ^ (if finish < length then "..." else "")

type search_match = {
  label : string;
  score : int;
  text : string;
}

let compare_matches left right =
  let by_score = compare right.score left.score in
  if by_score <> 0 then by_score else String.compare left.label right.label

let match_in_text ~label text terms =
  let text = normalize_search_text text in
  let score = score_terms text terms in
  if score = 0 then []
  else [ { label; score; text = snippet_around text terms } ]

let matches_in_lines ~label text terms =
  let rec loop number acc = function
    | [] -> List.rev acc
    | line :: rest ->
      let line = normalize_search_text line in
      let score = score_terms line terms in
      let acc =
        if score > 0 then
          { label = Printf.sprintf "%s:%d" label number; score;
            text = snippet_around line terms }
          :: acc
        else acc
      in
      loop (number + 1) acc rest
  in
  loop 1 [] (String.split_on_char '\n' text)

let collect_artifacts ~workspace ~max_files =
  let bounded = ref false in
  let count = ref 0 in
  let rec walk prefix =
    let directory =
      if prefix = "" then workspace else Filename.concat workspace prefix
    in
    let* names =
      try Ok (Array.to_list (Sys.readdir directory) |> List.sort String.compare) with
      | Sys_error message -> Error message
    in
    let rec loop acc = function
      | [] -> Ok (List.rev acc)
      | name :: rest ->
        if hidden name then loop acc rest
        else if !count >= max_files then (
          bounded := true;
          loop acc rest)
        else
          let child_relative =
            if prefix = "" then name else Filename.concat prefix name
          in
          let child = Filename.concat workspace child_relative in
          (try
             let stats = Unix.lstat child in
             if stats.Unix.st_kind = Unix.S_DIR then (
               let* nested = walk child_relative in
               loop (List.rev_append nested acc) rest)
             else if stats.Unix.st_kind = Unix.S_REG then (
               count := !count + 1;
               loop (child_relative :: acc) rest)
             else loop acc rest
           with Unix.Unix_error (error, operation, argument) ->
             Error (child_relative ^ ": " ^ unix_error operation argument error))
    in
    loop [] names
  in
  match walk "" with
  | Ok files -> Ok (List.sort String.compare files, !bounded)
  | Error error -> Error error

let entry_id_label (entry : Session.entry) =
  Option.value ~default:"?" entry.Session.id

let render_entry index (entry : Session.entry) =
  let json = Session.json entry in
  let fallback () = Ok (Yojson.Basic.to_string json) in
  let body =
    match entry.Session.kind with
    | "message" -> (
      match Util.field "message" json with
      | Some message ->
        let* text = Content.answer_text message in
        let role =
          match Util.string_field "role" message with
          | Some role -> Printf.sprintf "role: %s\n\n" role
          | None -> ""
        in
        Ok (role ^ text)
      | None -> Error "message entry has no message object")
    | "compaction" -> (
      match Util.string_field "summary" json,
            Util.string_field "firstKeptEntryId" json with
      | Some summary, Some first_kept ->
        Ok
          (Printf.sprintf "Summary: %s\nFirst kept entry: %s" summary first_kept)
      | _ -> fallback ())
    | "branch_summary" -> (
      match Util.string_field "summary" json with
      | Some summary -> Ok (Printf.sprintf "Branch summary: %s" summary)
      | None -> fallback ())
    | "custom_message" -> (
      match Content.answer_text json with
      | Ok text -> Ok text
      | Error _ -> fallback ())
    | "custom" -> (
      match Util.string_field "customType" json, Util.field "data" json with
      | Some "boilerplate.rollback", Some (`Assoc fields) -> (
        match List.assoc_opt "targetId" fields with
        | Some (`String target) ->
          Ok
            (Printf.sprintf "Rollback target entry: %s\nData: %s" target
               (Yojson.Basic.to_string (`Assoc fields)))
        | _ -> fallback ())
      | _ -> fallback ())
    | "context_edit" -> (
      match Util.string_field "targetId" json, Util.field "replacement" json with
      | Some target, Some replacement -> (
        match replacement with
        | `Null ->
          Ok (Printf.sprintf "Context edit target=%s replacement=null" target)
        | `Assoc fields -> (
          match List.assoc_opt "content" fields with
          | Some content -> (
            match Content.answer_text (`Assoc ["content", content]) with
            | Ok text ->
              Ok
                (Printf.sprintf "Context edit target=%s\nReplacement:\n%s" target text)
            | Error _ ->
              Ok
                (Printf.sprintf "Context edit target=%s\nReplacement: %s" target
                   (Yojson.Basic.to_string replacement)))
          | None -> fallback ())
        | _ ->
          Ok
            (Printf.sprintf "Context edit target=%s\nReplacement: %s" target
               (Yojson.Basic.to_string replacement)))
      | _ -> fallback ())
    | _ -> fallback ()
  in
  Result.map
    (fun body ->
      Printf.sprintf "## raw offset=%d entry=%s kind=%s\n\n%s\n" index
        (entry_id_label entry) entry.Session.kind body)
    body

let execute_session_search ~session_dir arguments =
  let* query = required_string "query" arguments in
  let* () =
    if String.trim query = "" then Error "query must be non-empty" else Ok ()
  in
  let terms = query_terms query in
  let* () = if terms = [] then Error "query must be non-empty" else Ok () in
  let* limit =
    match Util.field "limit" arguments with
    | None -> Ok 5
    | Some (`Int value) when value >= 1 && value <= 20 -> Ok value
    | Some _ -> Error "limit must be an integer between 1 and 20"
  in
  let* page =
    match optional_int "page" arguments with
    | Ok (Some value) when value >= 1 -> Ok value
    | Ok None -> Ok 1
    | Ok (Some _) -> Error "page must be a positive integer"
    | Error error -> Error error
  in
  let* sessions, session_diagnostics = session_files session_dir in
  let* workspaces, workspace_diagnostics = workspace_directories session_dir in
  let diagnostics = ref (session_diagnostics @ workspace_diagnostics) in
  let bounded = ref false in
  let candidate_cap = ref false in
  let total_matches = ref 0 in
  let matches = ref [] in
  let add_found found =
    total_matches := !total_matches + List.length found;
    if !total_matches > max_candidates then (
      candidate_cap := true;
      bounded := true);
    matches :=
      take max_candidates (List.sort compare_matches (!matches @ found))
  in
  let render_session_entries session =
    let rec loop index acc = function
      | [] -> Ok (List.rev acc)
      | entry :: rest -> (
        match render_entry index entry with
        | Error error ->
          Error (Printf.sprintf "raw offset %d: %s" index error)
        | Ok text -> loop (index + 1) ((index, entry, text) :: acc) rest)
    in
    loop 0 [] session.Session.entries
  in
  let search_session file =
    try
      match Store.read ~session_dir ~id:file.id with
      | Error error ->
        diagnostics :=
          (Printf.sprintf "skipped session %s: %s" file.id error) :: !diagnostics
      | Ok session -> (
        match render_session_entries session with
        | Error error ->
          diagnostics :=
            (Printf.sprintf "skipped session %s: %s" file.id error) :: !diagnostics
        | Ok rendered ->
          List.iter
            (fun (index, entry, text) ->
              let label =
                Printf.sprintf "session:%s entry=%s offset=%d" file.id
                  (entry_id_label entry) index
              in
              add_found (match_in_text ~label text terms))
            rendered)
    with
    | Unix.Unix_error (error, operation, argument) ->
      diagnostics :=
        (Printf.sprintf "skipped session %s: %s" file.id
           (unix_error operation argument error))
        :: !diagnostics
    | Sys_error message ->
      diagnostics :=
        (Printf.sprintf "skipped session %s: %s" file.id message) :: !diagnostics
  in
  List.iter search_session sessions;
  let artifact_sources = ref [] in
  let add_artifact_source id relative path =
    if List.length !artifact_sources >= max_files then bounded := true
    else artifact_sources := (id, relative, path) :: !artifact_sources
  in
  let rec add_workspaces = function
    | [] -> Ok ()
    | (id, workspace) :: rest ->
      if List.length !artifact_sources >= max_files then (
        bounded := true;
        Ok ())
      else
        let remaining = max_files - List.length !artifact_sources in
        (match collect_artifacts ~workspace ~max_files:remaining with
         | Error error ->
           diagnostics :=
             (Printf.sprintf "workspace %s: %s" id error) :: !diagnostics;
           add_workspaces rest
         | Ok (files, collection_bounded) ->
           if collection_bounded then bounded := true;
           List.iter
             (fun relative ->
               add_artifact_source id relative (Filename.concat workspace relative))
             files;
           add_workspaces rest)
  in
  let* () = add_workspaces workspaces in
  let artifact_sources = List.rev !artifact_sources in
  let files_read = ref 0 in
  let bytes_read = ref 0 in
  let rec search_artifacts = function
    | [] -> ()
    | (id, relative, path) :: rest ->
      let label = Printf.sprintf "workspace:%s/%s" id relative in
      if !files_read >= max_files || !bytes_read >= max_total_bytes then (
        bounded := true;
        search_artifacts rest)
      else (
        files_read := !files_read + 1;
        try
          let stats = Unix.lstat path in
          if stats.Unix.st_size > max_file_bytes
             || !bytes_read + stats.Unix.st_size > max_total_bytes
          then (
            bounded := true;
            diagnostics := (label ^ ": skipped by search size bound") :: !diagnostics;
            search_artifacts rest)
          else (
            match Util.read_text ~max_bytes:max_file_bytes path with
            | Error error ->
              diagnostics := (label ^ ": " ^ error) :: !diagnostics;
              search_artifacts rest
            | Ok text ->
              bytes_read := !bytes_read + String.length text;
              if is_binary text then (
                diagnostics := (label ^ ": skipped binary artifact") :: !diagnostics;
                search_artifacts rest)
              else (
                add_found (matches_in_lines ~label text terms);
                search_artifacts rest))
        with
        | Unix.Unix_error (error, operation, argument) ->
          diagnostics :=
            (label ^ ": " ^ unix_error operation argument error) :: !diagnostics;
          search_artifacts rest
        | Sys_error message ->
          diagnostics := (label ^ ": " ^ message) :: !diagnostics;
          search_artifacts rest)
  in
  search_artifacts artifact_sources;
  if !candidate_cap then
    diagnostics :=
      ("search candidate cap reached; results may be incomplete" :: !diagnostics);
  if !bounded && not !candidate_cap then
    diagnostics := ("search bounds reached; results may be incomplete" :: !diagnostics);
  let incomplete = !bounded || !diagnostics <> [] in
  let ranked = List.sort compare_matches !matches in
  let pages_for count =
    if count = 0 then 0 else (count + limit - 1) / limit
  in
  let total_pages = pages_for !total_matches in
  let retained_pages = pages_for (List.length ranked) in
  let page_beyond =
    if !total_matches = 0 then page > 1 else page > total_pages
  in
  let page_unavailable =
    !total_matches > 0 && not page_beyond && page > retained_pages
  in
  let page_matches =
    if page_beyond || page_unavailable then []
    else
      let rec drop count values =
        if count = 0 then values
        else match values with [] -> [] | _ :: rest -> drop (count - 1) rest
      in
      take limit (drop ((page - 1) * limit) ranked)
  in
  let stdout =
    if !total_matches = 0 && page > 1 then
      let prefix =
        if incomplete then
          "No matches in searched sources; search was incomplete; see diagnostics.\n"
        else ""
      in
      prefix
      ^ Printf.sprintf
          "Total matches: 0\nPage %d is beyond the available range; no pages are available.\n"
          page
    else if !total_matches = 0 then
      let wording =
        if incomplete then
          "No matches in searched sources; search was incomplete; see diagnostics.\n"
        else "No matches found.\n"
      in
      Printf.sprintf "%sTotal matches: 0\nPage %d\n" wording page
    else if page_beyond then
      let available =
        if total_pages = 0 then "no pages are available"
        else Printf.sprintf "available pages: 1..%d" total_pages
      in
      Printf.sprintf
        "Total matches: %d\nPage %d is beyond the available range; %s.\n"
        !total_matches page available
    else if page_unavailable then
      Printf.sprintf
        "Total matches: %d\nPage %d is unavailable because the 500-candidate cap was reached; retained available pages: 1..%d.\n"
        !total_matches page retained_pages
    else
      Printf.sprintf "Total matches: %d\nPage %d\n" !total_matches page
      ^ String.concat ""
          (List.map
             (fun match_ -> Printf.sprintf "%s: %s\n" match_.label match_.text)
             page_matches)
  in
  let truncated =
    incomplete || page_beyond || page_unavailable
    || !total_matches > List.length page_matches
  in
  success stdout ~stderr:(diagnostics_text !diagnostics) ~truncated

let execute_session_read ~session_dir arguments =
  let* id = required_string "id" arguments in
  let* () =
    if not (Store.valid_id id) then Error "id is not a valid session id" else Ok ()
  in
  let* entry_id =
    match Util.field "entry_id" arguments with
    | None -> Ok None
    | Some (`String value) -> Ok (Some value)
    | Some _ -> Error "entry_id must be a string"
  in
  let* () =
    if entry_id <> None
       && (Util.field "offset" arguments <> None
           || Util.field "limit" arguments <> None)
    then Error "entry_id cannot be combined with offset or limit"
    else Ok ()
  in
  let* offset =
    match optional_int "offset" arguments with
    | Ok (Some value) when value >= 0 -> Ok value
    | Ok None -> Ok 0
    | Ok (Some _) -> Error "offset must be a non-negative integer"
    | Error error -> Error error
  in
  let* limit =
    match Util.field "limit" arguments with
    | None -> Ok 20
    | Some (`Int value) when value >= 1 && value <= 50 -> Ok value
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
      Error (unix_error operation argument error)
    | Sys_error message -> Error message
  in
  let* session = Store.read ~session_dir ~id in
  let indexed = List.mapi (fun index entry -> index, entry) session.Session.entries in
  let* selected =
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
        |> take limit)
  in
  let rendered = ref [] in
  let truncated = ref false in
  let rec render = function
    | [] -> Ok ()
    | (index, entry) :: rest -> (
      match render_entry index entry with
      | Error error -> Error error
      | Ok text ->
        let text, entry_truncated = truncate text max_message_bytes in
        truncated := !truncated || entry_truncated;
        rendered := text :: !rendered;
        render rest)
  in
  let* () = render selected in
  let total = List.length session.Session.entries in
  let body, range =
    match selected with
    | [] ->
      ( Printf.sprintf "No entries at raw offset %d; total raw entries: %d.\n" offset total,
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
  if String.length text > max_read_output_bytes then (
    let text, _ = truncate text max_read_output_bytes in
    success text ~truncated:true)
  else success text ~truncated:!truncated
