let ( let* ) = Result.bind

let max_file_bytes = 1024 * 1024
let max_total_bytes = 16 * 1024 * 1024
let max_files = 100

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

let valid_utf8 text =
  let length = String.length text in
  let rec loop index =
    if index = length then true
    else
      let decoded = String.get_utf_8_uchar text index in
      Uchar.utf_decode_is_valid decoded
      && loop (index + Uchar.utf_decode_length decoded)
  in
  loop 0

type session_file = {
  id : string;
  name : string;
  path : string;
  mtime : float;
  size_bytes : int64;
  inode : int64 option;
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
                diagnostics :=
                  (name ^ ": path escapes the session directory") :: !diagnostics
              else
                let resolved_stats = Unix.stat resolved in
                files :=
                  { id;
                    name;
                    path = resolved;
                    mtime = resolved_stats.Unix.st_mtime;
                    size_bytes = Int64.of_int resolved_stats.Unix.st_size;
                    inode =
                      (if resolved_stats.Unix.st_ino = 0 then None
                       else Some (Int64.of_int resolved_stats.Unix.st_ino)) }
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

let render_entry_with_report index (entry : Session.entry) =
  let json, json_report = Hidden_unicode.clean_json (Session.json entry) in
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
      let text =
        Printf.sprintf "## raw offset=%d entry=%s kind=%s\n\n%s\n" index
          (entry_id_label entry) entry.Session.kind body
      in
      let text, _ = Hidden_unicode.clean ~coordinate:"session-entry" text in
      text, json_report)
    body

let render_entry index entry =
  Result.map fst (render_entry_with_report index entry)
