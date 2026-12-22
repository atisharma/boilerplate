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
  path : string;
  mtime : float;
  size : int;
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
                  { id; name; path = resolved; mtime = resolved_stats.Unix.st_mtime;
                    size = resolved_stats.Unix.st_size }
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
    if file.size > max_file_bytes then "?"
    else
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
  else
    let code = Char.code text.[index] in
    if code land 0xc0 = 0x80 then safe_cut text (index - 1) else index

let truncate text limit =
  if String.length text <= limit then text, false
  else
    let marker = "\n[output truncated]" in
    let cut = safe_cut text (limit - String.length marker) in
    String.sub text 0 cut ^ marker, true

let snippet line =
  let line = String.trim line in
  if String.length line <= max_snippet_bytes then line
  else
    let cut = safe_cut line (max_snippet_bytes - 3) in
    String.sub line 0 cut ^ "..."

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

let literal_score text query =
  let text = String.lowercase_ascii text in
  let query = String.lowercase_ascii query in
  let rec loop offset score =
    if offset + String.length query > String.length text then score
    else if String.sub text offset (String.length query) = query then
      loop (offset + String.length query) (score + 1)
    else loop (offset + 1) score
  in
  if query = "" then 0 else loop 0 0

type search_match = {
  path : string;
  line : int;
  score : int;
  text : string;
}

let compare_matches left right =
  let by_score = compare right.score left.score in
  if by_score <> 0 then by_score
  else
    let by_path = String.compare left.path right.path in
    if by_path <> 0 then by_path else compare left.line right.line

let matches_in_text ~path text query =
  let rec loop number acc = function
    | [] -> List.rev acc
    | line :: rest ->
      let score = literal_score line query in
      let acc =
        if score > 0 then
          { path; line = number; score; text = snippet line } :: acc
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

type search_source =
  | Session_source of session_file
  | Artifact_source of string * string * string

let execute_session_search ~session_dir arguments =
  let* query = required_string "query" arguments in
  let* () =
    if String.trim query = "" then Error "query must be non-empty" else Ok ()
  in
  let* limit =
    match Util.field "limit" arguments with
    | None -> Ok 5
    | Some (`Int value) when value >= 1 && value <= 20 -> Ok value
    | Some _ -> Error "limit must be an integer between 1 and 20"
  in
  let* sessions, session_diagnostics = session_files session_dir in
  let* workspaces, workspace_diagnostics = workspace_directories session_dir in
  let diagnostics = ref (session_diagnostics @ workspace_diagnostics) in
  let bounded = ref false in
  let files_read = ref 0 in
  let bytes_read = ref 0 in
  let matches = ref [] in
  let sources = ref [] in
  let add_source source =
    if List.length !sources >= max_files then bounded := true
    else sources := source :: !sources
  in
  let rec add_sessions = function
    | [] -> ()
    | session :: rest ->
      if List.length !sources >= max_files then bounded := true
      else (
        add_source (Session_source session);
        add_sessions rest)
  in
  add_sessions sessions;
  let rec add_workspaces = function
    | [] -> Ok ()
    | (id, workspace) :: rest ->
      if List.length !sources >= max_files then (
        bounded := true;
        Ok ())
      else
        let remaining = max_files - List.length !sources in
        (match collect_artifacts ~workspace ~max_files:remaining with
         | Error error ->
           diagnostics :=
             (Printf.sprintf "workspace %s: %s" id error) :: !diagnostics;
           add_workspaces rest
         | Ok (files, collection_bounded) ->
           if collection_bounded then bounded := true;
           List.iter
             (fun relative ->
               add_source
                 (Artifact_source (id, relative, Filename.concat workspace relative)))
             files;
           add_workspaces rest)
  in
  let* () = add_workspaces workspaces in
  let sources = List.rev !sources in
  let add_source_matches path text =
    let found = matches_in_text ~path text query in
    let room = max_candidates - List.length !matches in
    let found =
      if List.length found > room then (
        bounded := true;
        take room found)
      else found
    in
    matches := !matches @ found
  in
  let rec search = function
    | [] -> Ok ()
    | source :: rest ->
      if !files_read >= max_files || !bytes_read >= max_total_bytes then (
        bounded := true;
        search rest)
      else
        let path, label, is_session, id =
          match source with
          | Session_source file ->
            file.path, Printf.sprintf "session:%s" file.id, true, file.id
          | Artifact_source (id, relative, path) ->
            path, Printf.sprintf "workspace:%s/%s" id relative, false, id
        in
        files_read := !files_read + 1;
        (try
           let stats = Unix.lstat path in
           if stats.Unix.st_size > max_file_bytes
              || !bytes_read + stats.Unix.st_size > max_total_bytes
           then (
             bounded := true;
             diagnostics := (label ^ ": skipped by search size bound") :: !diagnostics;
             search rest)
           else (
             match Util.read_text ~max_bytes:max_file_bytes path with
             | Error error ->
               diagnostics := (label ^ ": " ^ error) :: !diagnostics;
               search rest
             | Ok text ->
               bytes_read := !bytes_read + String.length text;
               if is_session then (
                 match Store.read ~session_dir ~id with
                 | Error error ->
                   diagnostics :=
                     (Printf.sprintf "skipped session %s: %s" id error) :: !diagnostics;
                   search rest
                 | Ok _ ->
                   add_source_matches label text;
                   search rest)
               else if is_binary text then (
                 diagnostics := (label ^ ": skipped binary artifact") :: !diagnostics;
                 search rest)
               else (
                 add_source_matches label text;
                 search rest))
         with
         | Unix.Unix_error (error, operation, argument) ->
           diagnostics := (label ^ ": " ^ unix_error operation argument error) :: !diagnostics;
           search rest
         | Sys_error message ->
           diagnostics := (label ^ ": " ^ message) :: !diagnostics;
           search rest)
  in
  let* () = search sources in
  let ranked = List.sort compare_matches !matches |> take limit in
  let stdout =
    if ranked = [] then "No matches found.\n"
    else
      String.concat ""
        (List.map
           (fun match_ ->
             Printf.sprintf "%s:%d: %s\n" match_.path match_.line match_.text)
           ranked)
  in
  if !bounded && !diagnostics = [] then
    diagnostics := ("search bounds reached; results may be incomplete" :: !diagnostics);
  success stdout ~stderr:(diagnostics_text !diagnostics) ~truncated:!bounded

let render_message index message =
  let* text =
    Content.text (`Assoc ["content", message.Context.content])
  in
  let text, truncated = truncate text max_message_bytes in
  Ok
    (Printf.sprintf "## %d %s\n\n%s\n" index message.Context.role text, truncated)

let execute_session_read ~session_dir arguments =
  let* id = required_string "id" arguments in
  let* () =
    if not (Store.valid_id id) then Error "id is not a valid session id" else Ok ()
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
      else if stats.Unix.st_size > max_total_bytes then
        Error "session exceeds the bounded read size"
      else Ok ()
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error (unix_error operation argument error)
    | Sys_error message -> Error message
  in
  let* session = Store.read ~session_dir ~id in
  let* messages = Context.messages session in
  let selected =
    messages
    |> List.mapi (fun index message -> index, message)
    |> List.filter (fun (index, _) -> index >= offset)
    |> take limit
  in
  let rendered = ref [] in
  let truncated = ref false in
  let rec render = function
    | [] -> Ok ()
    | (index, message) :: rest -> (
      match render_message index message with
      | Error error -> Error error
      | Ok (text, message_truncated) ->
        truncated := !truncated || message_truncated;
        rendered := text :: !rendered;
        render rest)
  in
  let* () = render selected in
  let body =
    match List.rev !rendered with
    | [] -> "No messages.\n"
    | messages -> String.concat "\n" messages
  in
  let text = Printf.sprintf "# Session %s\n\n%s" id body in
  if String.length text > max_read_output_bytes then (
    truncated := true;
    let text, _ = truncate text max_read_output_bytes in
    success text ~truncated:true)
  else success text ~truncated:!truncated
