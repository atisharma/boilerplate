let ( let* ) = Result.bind

let max_file_bytes = 1024 * 1024
let max_write_bytes = 1024 * 1024
let max_list_files = 500
let max_search_files = 200
let max_search_bytes = 8 * 1024 * 1024
let max_search_candidates = 500
let max_snippet_bytes = 240
let max_list_output_bytes = 65536

let errorf format = Printf.ksprintf (fun message -> Error message) format

let success ?(stderr = "") ?(truncated = false) stdout =
  Ok { Tool.stdout; stderr; exit_code = 0; truncated }

let root () =
  match Sys.getenv_opt "OCAML_AGENT_MEMORY" with
  | Some value when value <> "" -> value
  | _ -> "./memory"

let required_string name arguments =
  match Util.field name arguments with
  | Some (`String value) -> Ok value
  | _ -> Error (name ^ " must be a string")

let optional_string name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`String value) -> Ok (Some value)
  | _ -> Error (name ^ " must be a string")

let target_enum values arguments =
  let* target = required_string "target" arguments in
  if List.mem target values then Ok target
  else
    Error
      (Printf.sprintf "target must be one of: %s" (String.concat ", " values))

let valid_relative_path path =
  if path = "" || not (Filename.is_relative path)
     || String.contains path '\000' || String.contains path '\\'
  then Error "path must be a non-empty relative path without backslashes"
  else
    let parts = String.split_on_char '/' path in
    if List.exists (fun part -> part = "" || part = "..") parts then
      Error "path contains an empty or traversal component"
    else Ok ()

let path_within root path =
  root = "/"
  || path = root
  ||
  let prefix = root ^ "/" in
  let length = String.length prefix in
  String.length path >= length && String.sub path 0 length = prefix

let unix_error operation argument error =
  Printf.sprintf "%s %s: %s" operation argument (Unix.error_message error)

let rec ensure_dir path =
  if path = "" || path = "." || path = "/" then Ok ()
  else
    let parent = Filename.dirname path in
    let* () =
      if parent = path then Ok () else ensure_dir parent
    in
    try
      Unix.mkdir path 0o755;
      Ok ()
    with
    | Unix.Unix_error (Unix.EEXIST, _, _) -> (
      try
        if (Unix.stat path).Unix.st_kind = Unix.S_DIR then Ok ()
        else errorf "%s: not a directory" path
      with Unix.Unix_error (error, operation, argument) ->
        errorf "%s: %s" path (unix_error operation argument error))
    | Unix.Unix_error (error, operation, argument) ->
      errorf "%s: %s" path (unix_error operation argument error)
    | Sys_error message -> Error message

let canonical_directory path =
  try
    let resolved = Unix.realpath path in
    if (Unix.lstat resolved).Unix.st_kind = Unix.S_DIR then Ok resolved
    else Error (path ^ " is not a directory")
  with
  | Unix.Unix_error (error, operation, argument) ->
    Error (path ^ ": " ^ unix_error operation argument error)
  | Sys_error message -> Error message

let ensure_root ~create path =
  if create then (
    let* () = ensure_dir path in
    canonical_directory path)
  else canonical_directory path

let ensure_relative_dirs root relative =
  if relative = "" || relative = "." then Ok ()
  else
    let rec loop current = function
      | [] -> Ok ()
      | part :: rest ->
        let next = Filename.concat current part in
        (try
           let stats = Unix.lstat next in
           if stats.Unix.st_kind = Unix.S_DIR then loop next rest
           else if stats.Unix.st_kind = Unix.S_LNK then
             Error (relative ^ ": symbolic links are not allowed in memory directories")
           else Error (relative ^ ": not a directory")
         with
         | Unix.Unix_error (Unix.ENOENT, _, _) -> (
           try
             Unix.mkdir next 0o755;
             loop next rest
           with Unix.Unix_error (error, operation, argument) ->
             Error (next ^ ": " ^ unix_error operation argument error))
         | Unix.Unix_error (error, operation, argument) ->
           Error (next ^ ": " ^ unix_error operation argument error))
    in
    loop root (String.split_on_char '/' relative)

let resolve_existing root relative =
  let* () = valid_relative_path relative in
  let candidate = Filename.concat root relative in
  try
    let resolved = Unix.realpath candidate in
    if not (path_within root resolved) then
      Error (relative ^ ": path escapes the memory root")
    else
      let stats = Unix.lstat resolved in
      if stats.Unix.st_kind <> Unix.S_REG then
        Error (relative ^ ": not a regular file")
      else Ok (resolved, stats.Unix.st_perm, stats.Unix.st_size)
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Error (relative ^ ": not found")
  | Unix.Unix_error (error, operation, argument) ->
    Error (relative ^ ": " ^ unix_error operation argument error)
  | Sys_error message -> Error message

type destination = {
  path : string;
  mode : int;
  exists : bool;
}

let resolve_destination root relative =
  let* () = valid_relative_path relative in
  let parent_relative = Filename.dirname relative in
  let* () =
    if parent_relative = "." then Ok ()
    else ensure_relative_dirs root parent_relative
  in
  let* parent = canonical_directory (Filename.concat root parent_relative) in
  if not (path_within root parent) then
    Error (relative ^ ": path escapes the memory root")
  else
    let candidate = Filename.concat parent (Filename.basename relative) in
    try
      let stats = Unix.lstat candidate in
      if stats.Unix.st_kind = Unix.S_REG then
        Ok { path = candidate; mode = stats.Unix.st_perm; exists = true }
      else if stats.Unix.st_kind = Unix.S_LNK then (
        try
          let resolved = Unix.realpath candidate in
          if not (path_within root resolved) then
            Error (relative ^ ": path escapes the memory root")
          else
            let target = Unix.lstat resolved in
            if target.Unix.st_kind <> Unix.S_REG then
              Error (relative ^ ": not a regular file")
            else
              Ok
                { path = resolved; mode = target.Unix.st_perm; exists = true }
        with
        | Unix.Unix_error (Unix.ENOENT, _, _) ->
          Error (relative ^ ": dangling symbolic link")
        | Unix.Unix_error (error, operation, argument) ->
          Error (relative ^ ": " ^ unix_error operation argument error)
        | Sys_error message -> Error message)
      else Error (relative ^ ": not a regular file")
    with
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
      Ok { path = candidate; mode = 0o644; exists = false }
    | Unix.Unix_error (error, operation, argument) ->
      Error (relative ^ ": " ^ unix_error operation argument error)
    | Sys_error message -> Error message

let read_required root relative =
  let* path, _, size = resolve_existing root relative in
  if size > max_file_bytes then
    Error (Printf.sprintf "%s exceeds %d bytes" relative max_file_bytes)
  else Util.read_text ~max_bytes:max_file_bytes path

let read_optional root relative =
  let candidate = Filename.concat root relative in
  try
    ignore (Unix.lstat candidate);
    let* text = read_required root relative in
    Ok (Some text)
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok None
  | Unix.Unix_error (error, operation, argument) ->
    Error (relative ^ ": " ^ unix_error operation argument error)
  | Sys_error message -> Error message

let remove_temp path =
  try Unix.unlink path with Unix.Unix_error _ | Sys_error _ -> ()

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec loop offset =
    if offset = Bytes.length bytes then Ok ()
    else
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      if written <= 0 then Error "could not write temporary memory file"
      else loop (offset + written)
  in
  loop 0

let write_atomic path mode contents =
  let directory = Filename.dirname path in
  let* temp =
    try Ok (Filename.temp_file ~temp_dir:directory ".memory" ".tmp") with
    | Sys_error message -> Error message
  in
  let result =
    try
      let fd = Unix.openfile temp [Unix.O_WRONLY; Unix.O_TRUNC] 0o600 in
      let write_result =
        try write_all fd contents with
        | Unix.Unix_error (error, operation, argument) ->
          Error (unix_error operation argument error)
      in
      let close_result =
        try
          Unix.close fd;
          Ok ()
        with Unix.Unix_error (error, operation, argument) ->
          Error (unix_error operation argument error)
      in
      match write_result, close_result with
      | Error error, _ -> Error error
      | Ok (), Error error -> Error error
      | Ok (), Ok () -> (
        try
          Unix.chmod temp mode;
          Unix.rename temp path;
          Ok ()
        with Unix.Unix_error (error, operation, argument) ->
          Error (unix_error operation argument error))
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error (unix_error operation argument error)
    | Sys_error message -> Error message
  in
  (match result with Error _ -> remove_temp temp | Ok () -> ());
  result

let write_destination root relative ~append content =
  if String.length content > max_write_bytes then
    Error (Printf.sprintf "content exceeds %d bytes" max_write_bytes)
  else
    let* root = ensure_root ~create:true root in
    let* destination = resolve_destination root relative in
    let* updated =
      if not append then Ok content
      else if not destination.exists then Ok content
      else
        let* original =
          try
            if (Unix.lstat destination.path).Unix.st_size > max_file_bytes then
              Error (relative ^ ": existing file exceeds append bound")
            else Util.read_text ~max_bytes:max_file_bytes destination.path
          with
          | Unix.Unix_error (error, operation, argument) ->
            Error (relative ^ ": " ^ unix_error operation argument error)
          | Sys_error message -> Error message
        in
        let separator =
          if original = "" || content = "" then ""
          else if String.ends_with ~suffix:"\n\n" original then ""
          else if String.ends_with ~suffix:"\n" original then "\n"
          else "\n\n"
        in
        if String.length original + String.length separator + String.length content
           > max_write_bytes
        then Error (Printf.sprintf "appended file exceeds %d bytes" max_write_bytes)
        else Ok (original ^ separator ^ content)
    in
    let* () = write_atomic destination.path destination.mode updated in
    Ok (String.length content, destination.exists)

let valid_date date =
  let length = String.length date in
  let digit index = date.[index] >= '0' && date.[index] <= '9' in
  if length <> 10 || date.[4] <> '-' || date.[7] <> '-'
     || not (List.for_all digit [0; 1; 2; 3; 5; 6; 8; 9])
  then false
  else
    let year = int_of_string (String.sub date 0 4) in
    let month = int_of_string (String.sub date 5 2) in
    let day = int_of_string (String.sub date 8 2) in
    let leap = year mod 400 = 0 || (year mod 4 = 0 && year mod 100 <> 0) in
    let days =
      [| 31; if leap then 29 else 28; 31; 30; 31; 30; 31; 31; 30; 31; 30; 31 |]
    in
    month >= 1 && month <= 12 && day >= 1 && day <= days.(month - 1)

let today_utc () =
  let time = Unix.gmtime (Unix.time ()) in
  Printf.sprintf "%04d-%02d-%02d" (time.Unix.tm_year + 1900)
    (time.Unix.tm_mon + 1) time.Unix.tm_mday

let optional_date arguments =
  let* date = optional_string "date" arguments in
  match date with
  | None -> Ok None
  | Some value when valid_date value -> Ok (Some value)
  | Some _ -> Error "date must be a valid YYYY-MM-DD date"

let take count values =
  let rec loop count acc = function
    | [] -> List.rev acc
    | _ when count = 0 -> List.rev acc
    | value :: rest -> loop (count - 1) (value :: acc) rest
  in
  loop count [] values

let hidden name = name <> "" && name.[0] = '.'

let collect_files ~root ~relative ~recursive ~max_files ~predicate =
  let bounded = ref false in
  let count = ref 0 in
  let rec walk prefix =
    let directory = if prefix = "" then root else Filename.concat root prefix in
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
          let child = Filename.concat root child_relative in
          (try
             let stats = Unix.lstat child in
             if stats.Unix.st_kind = Unix.S_DIR && recursive then (
               let* nested = walk child_relative in
               loop (List.rev_append nested acc) rest)
             else if stats.Unix.st_kind = Unix.S_REG && predicate name then (
               count := !count + 1;
               loop (child_relative :: acc) rest)
             else loop acc rest
           with Unix.Unix_error (error, operation, argument) ->
             Error (child_relative ^ ": " ^ unix_error operation argument error))
    in
    loop [] names
  in
  match walk relative with
  | Ok files -> Ok (List.sort String.compare files, !bounded)
  | Error error -> Error error

let optional_collect_files ~root ~relative ~recursive ~max_files ~predicate =
  let path = if relative = "" then root else Filename.concat root relative in
  try
    let stats = Unix.lstat path in
    if stats.Unix.st_kind = Unix.S_DIR then
      collect_files ~root ~relative ~recursive ~max_files ~predicate
    else if stats.Unix.st_kind = Unix.S_LNK then
      Error (relative ^ ": symbolic links are not allowed")
    else Ok ([], false)
  with Unix.Unix_error (Unix.ENOENT, _, _) -> Ok ([], false)
    | Unix.Unix_error (error, operation, argument) ->
      Error (relative ^ ": " ^ unix_error operation argument error)

let section label items =
  let body =
    match items with
    | [] -> "(none)\n"
    | _ ->
      String.concat "\n" (List.map (fun item -> "  " ^ item) items) ^ "\n"
  in
  label ^ ":\n" ^ body

let list_output root =
  let* root_files, root_bounded =
    collect_files ~root ~relative:"" ~recursive:false ~max_files:max_list_files
      ~predicate:(fun _ -> true)
  in
  let* notes, notes_bounded =
    optional_collect_files ~root ~relative:"notes" ~recursive:true
      ~max_files:max_list_files ~predicate:(fun _ -> true)
  in
  let* daily, daily_bounded =
    optional_collect_files ~root ~relative:"daily" ~recursive:false
      ~max_files:max_list_files
      ~predicate:(fun name ->
        Filename.check_suffix name ".md"
        && valid_date (Filename.chop_suffix name ".md"))
  in
  let recent = take 5 (List.rev daily) in
  let bounded = root_bounded || notes_bounded || daily_bounded in
  let text =
    section "Root files" root_files
    ^ section "Notes" notes
    ^ Printf.sprintf "Daily logs (%d total; recent up to 5):\n" (List.length daily)
    ^ (match recent with
       | [] -> "  (none)\n"
       | _ -> String.concat "\n" (List.map (fun path -> "  " ^ path) recent) ^ "\n")
  in
  if String.length text > max_list_output_bytes then
    let marker = "\n[list truncated]\n" in
    success
      (String.sub text 0 (max_list_output_bytes - String.length marker) ^ marker)
      ~truncated:true
  else success text ~truncated:bounded

let execute_read ~root arguments =
  let* target =
    target_enum ["long_term"; "scratchpad"; "daily"; "note"; "file"; "list"]
      arguments
  in
  let* date = optional_date arguments in
  let* supplied_path = optional_string "path" arguments in
  let* () =
    match supplied_path with
    | Some path -> valid_relative_path path
    | None -> Ok ()
  in
  let* root = ensure_root ~create:false root in
  match target with
  | "list" -> list_output root
  | "long_term" -> (
    let* text = read_required root "MEMORY.md" in
    success text)
  | "scratchpad" -> (
    let* text = read_required root "SCRATCHPAD.md" in
    success text)
  | "daily" -> (
    let date = match date with Some value -> value | None -> today_utc () in
    let* text = read_required root (Filename.concat "daily" (date ^ ".md")) in
    success text)
  | "note" -> (
    let* path = required_string "path" arguments in
    let* () = valid_relative_path path in
    let* text = read_required root (Filename.concat "notes" path) in
    success text)
  | "file" -> (
    let* path = required_string "path" arguments in
    let* text = read_required root path in
    success text)
  | _ -> assert false

let write_confirmation relative mode bytes =
  Printf.sprintf "wrote %s mode=%s bytes=%d\n" relative mode bytes

let execute_write ~root arguments =
  let* target = target_enum ["long_term"; "daily"; "note"] arguments in
  let* content = required_string "content" arguments in
  let* mode =
    match Util.field "mode" arguments with
    | None -> Ok "append"
    | Some (`String "append") -> Ok "append"
    | Some (`String "overwrite") -> Ok "overwrite"
    | Some _ -> Error "mode must be append or overwrite"
  in
  let* date = optional_date arguments in
  let* supplied_path = optional_string "path" arguments in
  let* () =
    match supplied_path with
    | Some path -> valid_relative_path path
    | None -> Ok ()
  in
  let relative =
    match target with
    | "long_term" -> Ok "MEMORY.md"
    | "daily" ->
      let date = match date with Some value -> value | None -> today_utc () in
      Ok (Filename.concat "daily" (date ^ ".md"))
    | "note" -> (
      match Util.field "path" arguments with
      | Some (`String path) -> (
        let* () = valid_relative_path path in
        Ok (Filename.concat "notes" path))
      | _ -> Error "path is required for note writes")
    | _ -> assert false
  in
  let* relative = relative in
  let* bytes, _ =
    write_destination root relative ~append:(mode = "append") content
  in
  success (write_confirmation relative mode bytes)

let parse_checkbox line =
  let pending = "- [ ] " in
  let checked = "- [x] " in
  let checked_upper = "- [X] " in
  if String.starts_with ~prefix:pending line then
    Some (false, String.sub line (String.length pending)
            (String.length line - String.length pending))
  else if String.starts_with ~prefix:checked line then
    Some (true, String.sub line (String.length checked)
            (String.length line - String.length checked))
  else if String.starts_with ~prefix:checked_upper line then
    Some (true, String.sub line (String.length checked_upper)
            (String.length line - String.length checked_upper))
  else None

let checkbox_line done_ text =
  Printf.sprintf "- [%s] %s" (if done_ then "x" else " ") text

let contains text fragment =
  let fragment_length = String.length fragment in
  let rec loop index =
    index + fragment_length <= String.length text
    && (String.sub text index fragment_length = fragment || loop (index + 1))
  in
  fragment_length > 0 && loop 0

let scratchpad_text arguments action =
  match Util.field "text" arguments with
  | None when action = "add" || action = "done" || action = "undo" ->
    Error "text is required for add, done, and undo"
  | Some (`String text)
    when (action = "add" || action = "done" || action = "undo")
         && String.trim text = "" ->
    Error "text must be non-empty"
  | Some (`String text) when action = "add" &&
                             (String.contains text '\n' || String.contains text '\r') ->
    Error "scratchpad text must be one line"
  | Some (`String text) -> Ok (Some text)
  | Some _ -> Error "text must be a string"
  | None -> Ok None

let update_scratchpad root ~action ~text =
  let relative = "SCRATCHPAD.md" in
  let* root = ensure_root ~create:true root in
  let* original = read_optional root relative in
  let original = match original with Some text -> text | None -> "" in
  let lines = String.split_on_char '\n' original in
  let changed = ref 0 in
  let updated_lines =
    List.map
      (fun line ->
        match parse_checkbox line with
        | None -> line
        | Some (done_, text_) ->
          let matches =
            match action, text with
            | "done", Some needle -> not done_ && contains text_ needle
            | "undo", Some needle -> done_ && contains text_ needle
            | _ -> false
          in
          if matches then (
            changed := !changed + 1;
            checkbox_line (action = "done") text_)
          else line)
      lines
  in
  if (action = "done" || action = "undo") && !changed = 0 then
    Error ("no matching scratchpad items for " ^ action)
  else
    let updated_lines =
      if action = "clear_done" then
        List.filter
          (fun line ->
            match parse_checkbox line with
            | Some (true, _) -> false
            | _ -> true)
          updated_lines
      else updated_lines
    in
    let updated = String.concat "\n" updated_lines in
    let updated =
      if action = "add" then
        let text = match text with Some text -> text | None -> assert false in
        let addition = checkbox_line false text in
        if original = "" then addition ^ "\n"
        else if String.ends_with ~suffix:"\n" original then original ^ addition ^ "\n"
        else original ^ "\n" ^ addition ^ "\n"
      else updated
    in
    if String.length updated > max_write_bytes then
      Error (Printf.sprintf "scratchpad exceeds %d bytes" max_write_bytes)
    else
      let* destination = resolve_destination root relative in
      let* () = write_atomic destination.path destination.mode updated in
      if updated = "" then success "Scratchpad is empty.\n"
      else success updated

let execute_scratchpad ~root arguments =
  let* action =
    match Util.field "action" arguments with
    | Some (`String action)
      when List.mem action ["add"; "done"; "undo"; "clear_done"; "list"] ->
      Ok action
    | Some (`String _) ->
      Error "action must be add, done, undo, clear_done, or list"
    | _ -> Error "action must be a string"
  in
  let* text = scratchpad_text arguments action in
  if action = "list" then (
    let* root = ensure_root ~create:false root in
    match read_optional root "SCRATCHPAD.md" with
    | Error error -> Error error
    | Ok None -> success "Scratchpad is empty.\n"
    | Ok (Some "") -> success "Scratchpad is empty.\n"
    | Ok (Some text) -> success text)
  else if action = "clear_done" then (
    let* root = ensure_root ~create:true root in
    let* original = read_optional root "SCRATCHPAD.md" in
    match original with
    | None -> success "Scratchpad is empty.\n"
    | Some _ -> update_scratchpad root ~action ~text)
  else update_scratchpad root ~action ~text

let is_word_character character =
  match character with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

type token = { stem : string }

let stem word =
  let word = String.lowercase_ascii word in
  let length = String.length word in
  if length > 4 && String.ends_with ~suffix:"es" word then
    String.sub word 0 (length - 2)
  else if length > 3 && String.ends_with ~suffix:"s" word
          && not (String.ends_with ~suffix:"ss" word)
          && not (String.ends_with ~suffix:"is" word)
          && not (String.ends_with ~suffix:"us" word)
  then String.sub word 0 (length - 1)
  else word

let tokens text =
  let length = String.length text in
  let rec scan index acc =
    if index >= length then List.rev acc
    else if not (is_word_character text.[index]) then scan (index + 1) acc
    else
      let start = index in
      let rec finish index =
        if index < length && is_word_character text.[index] then finish (index + 1)
        else index
      in
      let finish = finish index in
      let word = String.sub text start (finish - start) in
      scan finish ({ stem = stem word } :: acc)
  in
  scan 0 []

let array_of_list values = Array.of_list values

let sequence_score haystack needle =
  if Array.length needle = 0 then 0
  else if Array.length needle > Array.length haystack then 0
  else
    let rec at offset index =
      if index = Array.length needle then true
      else if haystack.(offset + index).stem = needle.(index).stem then
        at offset (index + 1)
      else false
    in
    let rec loop offset score =
      if offset + Array.length needle > Array.length haystack then score
      else if at offset 0 then loop (offset + 1) (score + 1)
      else loop (offset + 1) score
    in
    loop 0 0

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

let line_matches line query =
  let query_tokens = array_of_list (tokens query) in
  if Array.length query_tokens = 0 then literal_score line query
  else sequence_score (array_of_list (tokens line)) query_tokens

let rec safe_cut text index =
  if index <= 0 then 0
  else
    let code = Char.code text.[index] in
    if code land 0xc0 = 0x80 then safe_cut text (index - 1) else index

let snippet line =
  let line = String.trim line in
  if String.length line <= max_snippet_bytes then line
  else
    let cut = safe_cut line (max_snippet_bytes - 3) in
    String.sub line 0 cut ^ "..."

let matching_lines text query =
  let rec loop number acc = function
    | [] -> List.rev acc
    | line :: rest ->
      let score = line_matches line query in
      let acc = if score > 0 then (number, score, snippet line) :: acc else acc in
      loop (number + 1) acc rest
  in
  loop 1 [] (String.split_on_char '\n' text)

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

let execute_search ~root arguments =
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
  let* root = ensure_root ~create:false root in
  let* files, collection_bounded =
    collect_files ~root ~relative:"" ~recursive:true ~max_files:max_search_files
      ~predicate:(fun name -> Filename.check_suffix name ".md")
  in
  let files =
    List.map (fun relative -> relative, Filename.concat root relative) files
  in
  let bounded = ref collection_bounded in
  let diagnostics = ref [] in
  let matches = ref [] in
  let files_read = ref 0 in
  let bytes_read = ref 0 in
  let rec search = function
    | [] -> Ok ()
    | (relative, path) :: rest ->
      if !files_read >= max_search_files || !bytes_read >= max_search_bytes then (
        bounded := true;
        search rest)
      else
        try
          let stats = Unix.lstat path in
          if stats.Unix.st_size > max_file_bytes
             || !bytes_read + stats.Unix.st_size > max_search_bytes
          then (
            bounded := true;
            diagnostics :=
              (relative ^ ": skipped by search size bound") :: !diagnostics;
            search rest)
          else (
            files_read := !files_read + 1;
            match Util.read_text ~max_bytes:max_file_bytes path with
            | Error error ->
              diagnostics := (relative ^ ": " ^ error) :: !diagnostics;
              search rest
            | Ok text ->
              bytes_read := !bytes_read + String.length text;
              let found =
                List.map
                  (fun (line, score, text) ->
                    { path = relative; line; score; text })
                  (matching_lines text query)
              in
              let room = max_search_candidates - List.length !matches in
              let found =
                if List.length found > room then (
                  bounded := true;
                  take room found)
                else found
              in
              matches := !matches @ found;
              search rest)
        with
        | Unix.Unix_error (error, operation, argument) ->
          diagnostics :=
            (relative ^ ": " ^ unix_error operation argument error) :: !diagnostics;
          search rest
        | Sys_error message ->
          diagnostics := (relative ^ ": " ^ message) :: !diagnostics;
          search rest
  in
  let* () = search files in
  let ranked =
    List.sort compare_matches !matches |> take limit
  in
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
  let stderr =
    match List.rev !diagnostics with
    | [] -> ""
    | items -> String.concat "\n" items ^ "\n"
  in
  success stdout ~stderr ~truncated:!bounded
