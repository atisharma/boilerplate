let ( let* ) = Result.bind

let max_file_bytes = 1024 * 1024
let max_write_bytes = 1024 * 1024
let max_list_files = 500
let max_search_files = 200
let max_search_bytes = 8 * 1024 * 1024
let max_search_candidates = 500
let max_snippet_bytes = 240
let max_change_snippet_bytes = 120
let max_list_output_bytes = 65536

let errorf format = Printf.ksprintf (fun message -> Error message) format

let success ?(stderr = "") ?(truncated = false) stdout =
  Ok { Tool.stdout; stderr; exit_code = 0; truncated }

let root () =
  match Sys.getenv_opt "BOILERPLATE_MEMORY" with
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

let target_root root target =
  if target = "subject" then Filename.concat root "subjects" else root

let ensure_target_root ~create root target =
  if target <> "subject" then ensure_root ~create root
  else
    let* memory_root = ensure_root ~create root in
    let subjects = target_root memory_root "subject" in
    (* Return the canonical subjects directory so downstream resolution cannot
       escape into notes/ or MEMORY.md through an in-root symlink. *)
    let validate () =
      let stats = Unix.lstat subjects in
      if stats.Unix.st_kind = Unix.S_LNK then
        Error "subjects: symbolic links are not allowed in memory directories"
      else if stats.Unix.st_kind <> Unix.S_DIR then
        Error "subjects: not a directory"
      else canonical_directory subjects
    in
    try validate ()
    with
    | Unix.Unix_error(Unix.ENOENT, _, _) when create ->
      let* () = ensure_dir subjects in
      validate ()
    | Unix.Unix_error(Unix.ENOENT, _, _) -> Error "subjects: not found"
    | Unix.Unix_error(error, operation, argument) ->
      Error (subjects ^ ": " ^ unix_error operation argument error)
    | Sys_error message -> Error message

let display_relative target relative =
  if target = "subject" then Filename.concat "subjects" relative else relative

let valid_subject_filename path =
  let base = Filename.chop_suffix (Filename.basename path) ".md" in
  let length = String.length base in
  let valid_character = function
    | 'a' .. 'z' | '0' .. '9' | '-' -> true
    | _ -> false
  in
  let rec characters index previous_hyphen =
    if index = length then not previous_hyphen
    else
      let character = base.[index] in
      valid_character character
      && not (character = '-' && (index = 0 || previous_hyphen))
      && characters (index + 1) (character = '-')
  in
  length >= 1 && length <= 64 && characters 0 false

let subject_style_warning target root relative =
  if target <> "subject" then ""
  else
    match Util.read_text ~max_bytes:max_file_bytes (Filename.concat root relative) with
    | Error _ -> ""
    | Ok text ->
      let warnings =
        (if valid_subject_filename relative then []
         else ["filename should be kebab-case"])
        @
        (match String.split_on_char '\n' text with
         | line :: _
           when String.starts_with ~prefix:"# " line
                && String.trim
                     (String.sub line 2 (String.length line - 2)) <> "" ->
           []
         | _ -> ["first line should be '# Title'"])
      in
      match warnings with
      | [] -> ""
      | _ ->
        Printf.sprintf "warning: %s: %s\n" (display_relative target relative)
          (String.concat "; " warnings)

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

(* Atomic replacement preserves the destination mode. No file or directory
   fsync is performed, so a crash can lose the rename. *)
let write_atomic path mode contents =
  let contents = Hidden_unicode.strip contents in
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

(* Cooperating-process advisory lock. O_EXCL creation is deliberate rather
   than lockf: the lock file is a persistent on-disk claim, and a crash can
   leave it behind. Stale locks require manual removal; this timeout does not
   reclaim them. technical-debt: stale recovery is deferred; ceiling is
   cooperating processes only. Upgrade path: adopt an OS lock protocol with
   explicit stale handling if that contract is needed. *)
let lock_timeout_seconds = 5.0

let rec acquire_lock ~label lock_path started =
  try
    let fd =
      Unix.openfile lock_path [Unix.O_RDWR; Unix.O_CREAT; Unix.O_EXCL] 0o600
    in
    Ok fd
  with
  | Unix.Unix_error (Unix.EEXIST, _, _) -> (
    let stats =
      try Some (Unix.lstat lock_path) with Unix.Unix_error _ -> None
    in
    match stats with
    | Some stats when stats.Unix.st_kind <> Unix.S_REG ->
      Error (label ^ " lock path is not a regular file")
    | _ ->
      if Unix.gettimeofday () -. started >= lock_timeout_seconds then
        Error ("timed out waiting for " ^ label ^ " lock")
      else (
        Unix.sleepf 0.01;
        acquire_lock ~label lock_path started))
  | Unix.Unix_error (error, operation, argument) ->
    Error (unix_error operation argument error)
  | Sys_error message -> Error message

let with_lock_file ~label lock_path f =
  let started = Unix.gettimeofday () in
  match acquire_lock ~label lock_path started with
  | Error error -> Error error
  | Ok fd ->
    Fun.protect
      ~finally:(fun () ->
        (try Unix.close fd with Unix.Unix_error _ -> ());
        try Unix.unlink lock_path with
        | Unix.Unix_error _ | Sys_error _ -> ())
      (fun () -> f ())

let with_memory_target_lock path f =
  let lock_path =
    Filename.concat (Filename.dirname path)
      ("." ^ Filename.basename path ^ ".lock")
  in
  with_lock_file ~label:"memory" lock_path f

let write_destination root relative ~append content =
  let content, content_report = Hidden_unicode.clean ~coordinate:"content" content in
  let report = ref content_report in
  if String.length content > max_write_bytes then
    Error (Printf.sprintf "content exceeds %d bytes" max_write_bytes)
  else
    let* root = ensure_root ~create:true root in
    let* destination = resolve_destination root relative in
    with_memory_target_lock destination.path (fun () ->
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
          let original, original_report = Hidden_unicode.clean ~coordinate:"file" original in
          report := Hidden_unicode.combine !report original_report;
          let separator =
            if original = "" || content = "" then ""
            else if String.ends_with ~suffix:"\n\n" original then ""
            else if String.ends_with ~suffix:"\n" original then "\n"
            else "\n\n"
          in
          if String.length original + String.length separator + String.length content
             > max_write_bytes
          then
            Error
              (Printf.sprintf "appended file exceeds %d bytes" max_write_bytes)
          else Ok (original ^ separator ^ content)
      in
      let* () = write_atomic destination.path destination.mode updated in
      Ok (String.length content, destination.exists, !report))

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

let optional_replace_all arguments =
  match Util.field "replaceAll" arguments with
  | None -> Ok false
  | Some (`Bool value) -> Ok value
  | Some _ -> Error "replaceAll must be a boolean"

let memory_target arguments target =
  let* date = optional_date arguments in
  let* supplied_path = optional_string "path" arguments in
  let* () =
    match target, supplied_path with
    | ("long_term" | "daily"), Some _ ->
      Error "path is not allowed for this memory target"
    | _ -> (
      match supplied_path with
      | Some path -> valid_relative_path path
      | None -> Ok ())
  in
  match target with
  | "long_term" -> Ok "MEMORY.md"
  | "daily" ->
    let date = match date with Some value -> value | None -> today_utc () in
    Ok (Filename.concat "daily" (date ^ ".md"))
  | "note" -> (
    match supplied_path with
    | Some path -> Ok (Filename.concat "notes" path)
    | None -> Error "path is required for note target")
  | "subject" -> (
    match supplied_path with
    | Some path when Filename.check_suffix path ".md" -> Ok path
    | Some _ -> Error "subject path must use the .md extension"
    | None -> Error "path is required for subject target")
  | _ -> Error ("unsupported memory target: " ^ target)

let take count values =
  let rec loop count acc = function
    | [] -> List.rev acc
    | _ when count = 0 -> List.rev acc
    | value :: rest -> loop (count - 1) (value :: acc) rest
  in
  loop count [] values

let hidden name = name <> "" && name.[0] = '.'

(* Search includes symlink candidates so the read-time resolver can diagnose
   escapes; other callers retain regular-file-only enumeration. *)
let collect_files ~include_symlinks ~root ~relative ~recursive ~max_files
    ~predicate =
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
             else if
               (stats.Unix.st_kind = Unix.S_REG
                || (include_symlinks && stats.Unix.st_kind = Unix.S_LNK))
               && predicate name
             then (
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
      collect_files ~include_symlinks:false ~root ~relative ~recursive ~max_files
        ~predicate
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
    collect_files ~include_symlinks:false ~root ~relative:"" ~recursive:false
      ~max_files:max_list_files
      ~predicate:(fun _ -> true)
  in
  let* notes, notes_bounded =
    optional_collect_files ~root ~relative:"notes" ~recursive:true
      ~max_files:max_list_files ~predicate:(fun _ -> true)
  in
  let* subjects, subjects_bounded =
    optional_collect_files ~root ~relative:"subjects" ~recursive:true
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
  let bounded = root_bounded || notes_bounded || subjects_bounded || daily_bounded in
  let text =
    section "Root files" root_files
    ^ section "Notes" notes
    ^ (if subjects = [] then "" else section "Subjects" subjects)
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

let execute_read_raw ~root arguments =
  let* target =
    target_enum ["long_term"; "scratchpad"; "daily"; "note"; "subject"; "file"; "list"]
      arguments
  in
  let* date = optional_date arguments in
  let* supplied_path = optional_string "path" arguments in
  let* () =
    match target, supplied_path with
    | ("long_term" | "scratchpad" | "daily" | "list"), Some _ ->
      Error "path is not allowed for this memory target"
    | _ -> (
      match supplied_path with
      | Some path -> valid_relative_path path
      | None -> Ok ())
  in
  let* root = ensure_root ~create:true root in
  let* root = ensure_target_root ~create:false root target in
  match target with
  | "list" -> list_output root
  | "long_term" -> (
    let* text = read_optional root "MEMORY.md" in
    success (match text with None -> "" | Some text -> text))
  | "scratchpad" -> (
    let* text = read_optional root "SCRATCHPAD.md" in
    success (match text with None -> "" | Some text -> text))
  | "daily" -> (
    let date = match date with Some value -> value | None -> today_utc () in
    let* text = read_required root (Filename.concat "daily" (date ^ ".md")) in
    success text)
  | "note" -> (
    let* path = required_string "path" arguments in
    let* () = valid_relative_path path in
    let* text = read_required root (Filename.concat "notes" path) in
    success text)
  | "subject" -> (
    let* relative = memory_target arguments "subject" in
    let* text = read_required root relative in
    success text)
  | "file" -> (
    let* path = required_string "path" arguments in
    let* text = read_required root path in
    success text)
  | _ -> Error ("unsupported read target: " ^ target)

let execute_read ~root arguments =
  let arguments, report = Hidden_unicode.clean_json arguments in
  match execute_read_raw ~root arguments with
  | Error error -> Error (Hidden_unicode.hidden_error report error)
  | Ok output -> Ok (Hidden_unicode.with_hidden_report report output)

let write_confirmation relative mode bytes =
  Printf.sprintf "wrote %s mode=%s bytes=%d\n" relative mode bytes

let execute_write_raw ~root ~hidden_report arguments =
  let* target = target_enum ["long_term"; "daily"; "note"; "subject"] arguments in
  let* content = required_string "content" arguments in
  let* mode =
    match Util.field "mode" arguments with
    | None -> Ok "append"
    | Some (`String "append") -> Ok "append"
    | Some (`String "overwrite") -> Ok "overwrite"
    | Some _ -> Error "mode must be append or overwrite"
  in
  let* relative = memory_target arguments target in
  let* root = ensure_target_root ~create:true root target in
  let* bytes, _, write_report =
    write_destination root relative ~append:(mode = "append") content
  in
  hidden_report := Hidden_unicode.combine !hidden_report write_report;
  let stderr = subject_style_warning target root relative in
  success ~stderr (write_confirmation (display_relative target relative) mode bytes)

let execute_write ~root arguments =
  let hidden_report = ref Hidden_unicode.empty in
  let arguments, report = Hidden_unicode.clean_json arguments in
  hidden_report := report;
  match execute_write_raw ~root ~hidden_report arguments with
  | Error error -> Error (Hidden_unicode.hidden_error !hidden_report error)
  | Ok output -> Ok (Hidden_unicode.with_hidden_report !hidden_report output)

let scratchpad_metadata_prefix = "<!-- scratchpad:"
let scratchpad_metadata_separator = " --> "

type scratchpad_item = {
  id : string;
  text : string;
  completed : bool;
  raw : string option;
  legacy : bool;
  source_line : int;
}

type scratchpad_line = Raw of string | Item of scratchpad_item

type scratchpad_document = {
  lines : scratchpad_line list;
  original : string;
  migrated : bool;
  exists : bool;
}

let substring_index text fragment start =
  let fragment_length = String.length fragment in
  let last = String.length text - fragment_length in
  let rec loop index =
    if index > last then None
    else if String.sub text index fragment_length = fragment then Some index
    else loop (index + 1)
  in
  if fragment_length = 0 then Some start else loop start

let contains text fragment = substring_index text fragment 0 <> None

let valid_scratchpad_id id =
  String.trim id <> ""
  && not
       (String.contains id '\n' || String.contains id '\r'
        || String.contains id '\000')
  && not (contains id " -->")

let validate_scratchpad_id name id =
  if valid_scratchpad_id id then Ok id
  else
    Error
      (name
     ^ " must be a non-empty single-line string without \" -->\"")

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

let parse_scratchpad_item line source_line =
  match parse_checkbox line with
  | None -> Ok None
  | Some (completed, rest) ->
    if String.starts_with ~prefix:scratchpad_metadata_prefix rest then (
      let start = String.length scratchpad_metadata_prefix in
      match substring_index rest scratchpad_metadata_separator start with
      | None -> Error "malformed scratchpad item: missing id metadata separator"
      | Some finish ->
        let id = String.sub rest start (finish - start) in
        if not (valid_scratchpad_id id) then
          Error "invalid scratchpad item id metadata"
        else
          let text_start = finish + String.length scratchpad_metadata_separator in
          let text =
            String.sub rest text_start (String.length rest - text_start)
          in
          Ok
            (Some
               { id; text; completed; raw = Some line; legacy = false; source_line }))
    else
      Ok
        (Some
           { id = ""; text = rest; completed; raw = Some line; legacy = true;
             source_line })

let render_scratchpad_item item =
  let checkbox = if item.completed then "- [x] " else "- [ ] " in
  checkbox ^ scratchpad_metadata_prefix ^ item.id
  ^ scratchpad_metadata_separator ^ item.text

let render_scratchpad_line = function
  | Raw line -> line
  | Item item -> (
    match item.raw with
    | Some raw when not item.legacy -> raw
    | _ -> render_scratchpad_item item)

let render_scratchpad_document lines =
  String.concat "\n" (List.map render_scratchpad_line lines)

let legacy_scratchpad_id source_line line =
  let digest = Digest.to_hex (Digest.string line) in
  Printf.sprintf "legacy-%d-%s" source_line (String.sub digest 0 12)

let parse_scratchpad_document ~exists original =
  let rec parse source_line acc = function
    | [] -> Ok (List.rev acc)
    | line :: rest -> (
      match parse_scratchpad_item line source_line with
      | Error error -> Error error
      | Ok None -> parse (source_line + 1) (Raw line :: acc) rest
      | Ok (Some item) ->
        parse (source_line + 1) (Item item :: acc) rest)
  in
  match parse 1 [] (String.split_on_char '\n' original) with
  | Error error -> Error error
  | Ok lines ->
    let rec check_existing_ids used = function
      | [] -> Ok used
      | Raw _ :: rest -> check_existing_ids used rest
      | Item item :: rest when item.legacy -> check_existing_ids used rest
      | Item item :: rest ->
        if List.mem item.id used then
          Error
            (Printf.sprintf "ambiguous scratchpad id %S: duplicate IDs" item.id)
        else check_existing_ids (item.id :: used) rest
    in
    (match check_existing_ids [] lines with
     | Error error -> Error error
     | Ok existing_ids ->
       let rec assign_legacy_ids used migrated acc = function
         | [] -> (List.rev acc, migrated)
         | Raw line :: rest ->
           assign_legacy_ids used migrated (Raw line :: acc) rest
         | Item item :: rest when not item.legacy ->
           assign_legacy_ids used migrated (Item item :: acc) rest
         | Item item :: rest ->
           let original_line =
             match item.raw with Some line -> line | None -> item.text
           in
           let base = legacy_scratchpad_id item.source_line original_line in
           let rec available_id suffix =
             let id =
               if suffix = 1 then base
               else Printf.sprintf "%s-%d" base suffix
             in
             if List.mem id used then available_id (suffix + 1) else id
           in
           let id = available_id 1 in
           let item = { item with id; raw = None; legacy = false } in
           assign_legacy_ids (id :: used) true (Item item :: acc) rest
       in
       let lines, migrated = assign_legacy_ids existing_ids false [] lines in
       Ok { lines; original; migrated; exists })

let load_scratchpad_document root =
  let* original = read_optional root "SCRATCHPAD.md" in
  match original with
  | None -> (
    match parse_scratchpad_document ~exists:false "" with
    | Ok document -> Ok document
    | Error error -> Error error)
  | Some text -> (
    match parse_scratchpad_document ~exists:true text with
    | Ok document -> Ok document
    | Error error -> Error error)

let write_scratchpad_document root document =
  let updated = render_scratchpad_document document.lines in
  if String.length updated > max_write_bytes then
    Error (Printf.sprintf "scratchpad exceeds %d bytes" max_write_bytes)
  else
    let* destination = resolve_destination root "SCRATCHPAD.md" in
    let* () = write_atomic destination.path destination.mode updated in
    Ok ()

let with_scratchpad_lock root f =
  let* root = ensure_root ~create:true root in
  with_lock_file ~label:"scratchpad"
    (Filename.concat root ".SCRATCHPAD.md.lock") (fun () -> f root)

let scratchpad_items document =
  List.filter_map
    (function Item item -> Some item | Raw _ -> None)
    document.lines

let find_scratchpad_item document id =
  match
    List.filter
      (function
        | Item item -> item.id = id
        | Raw _ -> false)
      document.lines
  with
  | [] -> Error (Printf.sprintf "unknown scratchpad id %S" id)
  | [Item item] -> Ok item
  | _ -> Error (Printf.sprintf "ambiguous scratchpad id %S" id)

let replace_scratchpad_item_slots lines replacements =
  let rec loop acc remaining = function
    | [] -> (
      match remaining with
      | [] -> Ok (List.rev acc)
      | _ -> Error "scratchpad item replacement count mismatch")
    | line :: rest -> (
      match line, remaining with
      | Raw _, _ -> loop (line :: acc) remaining rest
      | Item _, item :: more -> loop (Item item :: acc) more rest
      | Item _, [] -> Error "scratchpad item replacement count mismatch")
  in
  loop [] replacements lines

let rec scratchpad_item_index index id = function
  | [] -> Error (Printf.sprintf "unknown scratchpad id %S" id)
  | item :: _ when item.id = id -> Ok index
  | _ :: rest -> scratchpad_item_index (index + 1) id rest

let rec insert_scratchpad_item index item = function
  | [] when index = 0 -> Ok [item]
  | [] -> Error "scratchpad position is out of range"
  | head :: rest when index = 0 -> Ok (item :: head :: rest)
  | head :: rest -> (
    match insert_scratchpad_item (index - 1) item rest with
    | Ok reordered -> Ok (head :: reordered)
    | Error error -> Error error)

let scratchpad_text_field ~required arguments =
  match Util.field "text" arguments with
  | None when required -> Error "text is required"
  | None -> Ok None
  | Some (`String text) ->
    if String.trim text = "" then Error "text must be non-empty"
    else if String.contains text '\n' || String.contains text '\r' then
      Error "scratchpad text must be one line"
    else Ok (Some text)
  | Some _ -> Error "text must be a string"

let parse_scratchpad_add arguments =
  let* text = scratchpad_text_field ~required:true arguments in
  let* text =
    match text with
    | Some text -> Ok text
    | None -> Error "text is required"
  in
  let* id =
    match Util.field "id" arguments with
    | None -> Ok None
    | Some (`String id) -> (
      match validate_scratchpad_id "id" id with
      | Ok id -> Ok (Some id)
      | Error error -> Error error)
    | Some _ -> Error "id must be a string"
  in
  Ok (text, id)

let parse_scratchpad_update arguments =
  let* id =
    match Util.field "id" arguments with
    | None -> Error "id is required for update"
    | Some (`String id) -> validate_scratchpad_id "id" id
    | Some _ -> Error "id must be a string"
  in
  let* text = scratchpad_text_field ~required:false arguments in
  let* completed =
    match Util.field "done" arguments with
    | None -> Ok None
    | Some (`Bool completed) -> Ok (Some completed)
    | Some _ -> Error "done must be a boolean"
  in
  let* position =
    match Util.field "position" arguments with
    | None -> Ok None
    | Some (`Int position) when position >= 0 -> Ok (Some position)
    | Some (`Int _) -> Error "position must be a non-negative integer"
    | Some _ -> Error "position must be a non-negative integer"
  in
  Ok (id, text, completed, position)

let parse_scratchpad_remove arguments =
  match Util.field "id" arguments, Util.field "ids" arguments with
  | Some _, Some _ -> Error "remove accepts either id or ids, not both"
  | Some (`String id), None -> (
    match validate_scratchpad_id "id" id with
    | Ok id -> Ok ([id], true)
    | Error error -> Error error)
  | Some _, None -> Error "id must be a string"
  | None, Some (`List values) ->
    let rec parse_ids acc = function
      | [] -> Ok (List.rev acc)
      | `String id :: rest -> (
        match validate_scratchpad_id "ids entry" id with
        | Error error -> Error error
        | Ok id ->
          if List.mem id acc then
            Error (Printf.sprintf "ids contains duplicate id %S" id)
          else parse_ids (id :: acc) rest)
      | _ :: _ -> Error "ids must be an array of strings"
    in
    (match parse_ids [] values with
     | Error error -> Error error
     | Ok [] -> Error "ids must contain at least one id"
     | Ok ids -> Ok (ids, false))
  | None, Some _ -> Error "ids must be an array of strings"
  | None, None -> Error "remove requires id or ids"

let scratchpad_random_state = Random.State.make_self_init ()

let rec fresh_scratchpad_id used attempts =
  if attempts >= 100 then Error "could not generate a unique scratchpad id"
  else
    let id =
      Printf.sprintf "item-%06x%06x%06x%06x"
        (Random.State.int scratchpad_random_state 0x1000000)
        (Random.State.int scratchpad_random_state 0x1000000)
        (Random.State.int scratchpad_random_state 0x1000000)
        (Random.State.int scratchpad_random_state 0x1000000)
    in
    if List.mem id used then fresh_scratchpad_id used (attempts + 1) else Ok id

let remove_scratchpad_items document ids =
  let removed_last_without_newline =
    not (String.ends_with ~suffix:"\n" document.original)
    &&
    match List.rev document.lines with
    | Item item :: _ -> List.mem item.id ids
    | _ -> false
  in
  let lines =
    List.filter
      (function
        | Item item -> not (List.mem item.id ids)
        | Raw _ -> true)
      document.lines
  in
  if removed_last_without_newline && lines <> [] then lines @ [Raw ""]
  else lines

let append_scratchpad_item document item =
  let lines =
    if document.original = "" then [Item item; Raw ""]
    else if String.ends_with ~suffix:"\n" document.original then (
      let rec insert_before_trailing_empty acc = function
        | [] -> List.rev (Item item :: acc)
        | [Raw ""] -> List.rev (Raw "" :: Item item :: acc)
        | line :: rest -> insert_before_trailing_empty (line :: acc) rest
      in
      insert_before_trailing_empty [] document.lines)
    else document.lines @ [Item item; Raw ""]
  in
  { document with lines }

let execute_scratchpad_raw ~root arguments =
  let* action =
    match Util.field "action" arguments with
    | Some (`String action)
      when List.mem action ["list"; "add"; "update"; "remove"] ->
      Ok action
    | Some (`String _) -> Error "action must be list, add, update, or remove"
    | None -> Error "action is required"
    | Some _ -> Error "action must be a string"
  in

  match action with
  | "list" ->
    with_scratchpad_lock root (fun root ->
        let* document = load_scratchpad_document root in
        let* () =
          if document.migrated || not document.exists then
            write_scratchpad_document root document
          else Ok ()
        in
        let rendered = render_scratchpad_document document.lines in
        if rendered = "" then success "Scratchpad is empty.\n"
        else success rendered)
  | "add" -> (
    let* text, requested_id = parse_scratchpad_add arguments in
    with_scratchpad_lock root (fun root ->
        let* document = load_scratchpad_document root in
        let used = List.map (fun item -> item.id) (scratchpad_items document) in
        let* id =
          match requested_id with
          | Some id ->
            if List.mem id used then
              Error (Printf.sprintf "scratchpad id %S already exists" id)
            else Ok id
          | None -> fresh_scratchpad_id used 0
        in
        let item =
          { id; text; completed = false; raw = None; legacy = false;
            source_line = 0 }
        in
        let document = append_scratchpad_item document item in
        let* () = write_scratchpad_document root document in
        success (Printf.sprintf "added %s\n" id)))
  | "update" -> (
    let* id, text, completed, position = parse_scratchpad_update arguments in
    with_scratchpad_lock root (fun root ->
        let* document = load_scratchpad_document root in
        let* item = find_scratchpad_item document id in
        let items = scratchpad_items document in
        let* old_index = scratchpad_item_index 0 id items in
        let* () =
          match position with
          | Some position when position >= List.length items ->
            Error
              (Printf.sprintf
                 "position must be less than the number of scratchpad items (%d)"
                 (List.length items))
          | _ -> Ok ()
        in
        let text_changed =
          match text with Some text -> text <> item.text | None -> false
        in
        let completed_changed =
          match completed with
          | Some completed -> completed <> item.completed
          | None -> false
        in
        let updated_item =
          { item with
            text = (match text with Some text -> text | None -> item.text);
            completed =
              (match completed with
               | Some completed -> completed
               | None -> item.completed);
            raw =
              (if text_changed || completed_changed then None else item.raw) }
        in
        let new_items =
          List.map
            (fun current -> if current.id = id then updated_item else current)
            items
        in
        let* reordered =
          match position with
          | None -> Ok new_items
          | Some position ->
            let others =
              List.filter (fun current -> current.id <> id) new_items
            in
            insert_scratchpad_item position updated_item others
        in
        let* lines = replace_scratchpad_item_slots document.lines reordered in
        let position_changed =
          match position with Some position -> position <> old_index | None -> false
        in
        let* () =
          if document.migrated || text_changed || completed_changed
             || position_changed
          then
            write_scratchpad_document root { document with lines }
          else Ok ()
        in
        success (Printf.sprintf "updated %s\n" id)))
  | "remove" -> (
    let* ids, single = parse_scratchpad_remove arguments in
    with_scratchpad_lock root (fun root ->
        let* document = load_scratchpad_document root in
        let rec ensure_known = function
          | [] -> Ok ()
          | id :: rest -> (
            match find_scratchpad_item document id with
            | Ok _ -> ensure_known rest
            | Error error -> Error error)
        in
        let* () = ensure_known ids in
        let lines = remove_scratchpad_items document ids in
        let* () = write_scratchpad_document root { document with lines } in
        if single then success (Printf.sprintf "removed %s\n" (List.hd ids))
        else
          let count =
            List.length
              (List.filter
                 (function
                   | Item item -> List.mem item.id ids
                   | Raw _ -> false)
                 document.lines)
          in
          success (Printf.sprintf "removed %d item(s)\n" count)))
  | _ -> Error ("unsupported scratchpad action: " ^ action)

let execute_scratchpad ~root arguments =
  let arguments, report = Hidden_unicode.clean_json arguments in
  match execute_scratchpad_raw ~root arguments with
  | Error error -> Error (Hidden_unicode.hidden_error report error)
  | Ok output -> Ok (Hidden_unicode.with_hidden_report report output)

let strip_scratchpad_metadata line =
  match parse_scratchpad_item line 1 with
  | Ok (Some item) when item.id <> "" ->
    (if item.completed then "- [x] " else "- [ ] ") ^ item.text
  | _ -> line

let scratchpad_display ~root =
  let* output =
    execute_read ~root (`Assoc ["target", `String "scratchpad"])
  in
  let text =
    String.split_on_char '\n' output.Tool.stdout
    |> List.map strip_scratchpad_metadata
    |> String.concat "\n"
  in
  let rec drop_trailing_newlines text =
    let length = String.length text in
    if length > 0 && text.[length - 1] = '\n' then
      drop_trailing_newlines (String.sub text 0 (length - 1))
    else text
  in
  let text = drop_trailing_newlines text in
  Ok (if text = "" then "Scratchpad is empty." else text)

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

let find_substring text pattern start =
  (* An empty pattern has no match; advancing by zero would loop. *)
  if pattern = "" then None
  else
    let text_length = String.length text in
    let pattern_length = String.length pattern in
    let last = text_length - pattern_length in
    let rec loop index =
      if index > last then None
      else if text.[index] = pattern.[0]
              && (pattern_length = 1
                  || String.sub text index pattern_length = pattern) then
        Some index
      else loop (index + 1)
    in
    loop start

let count_occurrences text pattern =
  let pattern_length = String.length pattern in
  let rec loop offset count first =
    match find_substring text pattern offset with
    | None -> count, first
    | Some index ->
      let first = match first with Some _ -> first | None -> Some index in
      loop (index + pattern_length) (count + 1) first
  in
  loop 0 0 None

let replace_occurrences text pattern replacement =
  let pattern_length = String.length pattern in
  let buffer = Buffer.create (String.length text) in
  let rec loop offset =
    match find_substring text pattern offset with
    | None -> Buffer.add_substring buffer text offset (String.length text - offset)
    | Some index ->
      Buffer.add_substring buffer text offset (index - offset);
      Buffer.add_string buffer replacement;
      loop (index + pattern_length)
  in
  loop 0;
  Buffer.contents buffer

let first_line_number text index =
  let rec loop position line =
    if position >= index then line
    else
      loop (position + 1)
        (if text.[position] = '\n' then line + 1 else line)
  in
  loop 0 1

let change_snippet text =
  let text =
    if String.length text <= max_change_snippet_bytes then text
    else
      let cut = safe_cut text (max_change_snippet_bytes - 3) in
      String.sub text 0 cut ^ "..."
  in
  let buffer = Buffer.create (String.length text + 2) in
  String.iter
    (fun character ->
      match character with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | character ->
        let code = Char.code character in
        if code < 32 || code = 127 then
          Buffer.add_string buffer (Printf.sprintf "\\x%02X" code)
        else Buffer.add_char buffer character)
    text;
  Buffer.contents buffer

let change_confirmation action replacement relative count first original old_text new_text =
  let line = first_line_number original first in
  Printf.sprintf
    "%s %s: %s %d occurrence(s); first at line %d; old=\"%s\" new=\"%s\"\n"
    action relative replacement count line (change_snippet old_text)
    (change_snippet new_text)

let execute_exact_change ~root ~arguments ~forget ~hidden_report =
  let* target = target_enum ["long_term"; "daily"; "note"; "subject"] arguments in
  let* old_text = required_string "oldText" arguments in
  let* () =
    if old_text = "" then Error "oldText must be a non-empty string" else Ok ()
  in
  let* new_text =
    if forget then Ok "" else required_string "newText" arguments
  in
  let* replace_all = optional_replace_all arguments in
  let* relative = memory_target arguments target in
  let* root = ensure_target_root ~create:false root target in
  let* path, _, _ = resolve_existing root relative in
  with_memory_target_lock path (fun () ->
    let* path, mode, size = resolve_existing root relative in
    let* original =
      if size > max_file_bytes then
        Error (Printf.sprintf "%s exceeds %d bytes" relative max_file_bytes)
      else
        Util.read_text ~max_bytes:max_file_bytes
          ~max_message:(Printf.sprintf "%s exceeds %d bytes" relative max_file_bytes)
          path
    in
    let original, original_report = Hidden_unicode.clean ~coordinate:"file" original in
    hidden_report := Hidden_unicode.combine !hidden_report original_report;
    let count, first = count_occurrences original old_text in
    if count = 0 then Error (Printf.sprintf "oldText was not found in %s" relative)
    else if count > 1 && not replace_all then
      Error
        (Printf.sprintf
           "oldText occurs %d times in %s; provide more context or set replaceAll=true"
           count relative)
    else if String.length new_text > max_write_bytes then
      Error (Printf.sprintf "updated file exceeds %d bytes" max_write_bytes)
    else
      let* first =
        match first with
        | Some index -> Ok index
        | None -> Error "replacement has no first occurrence"
      in
      let updated = replace_occurrences original old_text new_text in
      if String.length updated > max_write_bytes then
        Error (Printf.sprintf "updated file exceeds %d bytes" max_write_bytes)
      else
        let* () = write_atomic path mode updated in
        let action, replacement =
          if forget then "forgot", "removed" else "edited", "replaced"
        in
        let stderr = subject_style_warning target root relative in
        success ~stderr
          (change_confirmation action replacement
             (display_relative target relative) count first original old_text
             new_text))

let execute_edit ~root arguments =
  let hidden_report = ref Hidden_unicode.empty in
  let arguments, report = Hidden_unicode.clean_json arguments in
  hidden_report := report;
  match execute_exact_change ~root ~arguments ~forget:false ~hidden_report with
  | Error error -> Error (Hidden_unicode.hidden_error !hidden_report error)
  | Ok output -> Ok (Hidden_unicode.with_hidden_report !hidden_report output)

let execute_forget ~root arguments =
  let hidden_report = ref Hidden_unicode.empty in
  let arguments, report = Hidden_unicode.clean_json arguments in
  hidden_report := report;
  match execute_exact_change ~root ~arguments ~forget:true ~hidden_report with
  | Error error -> Error (Hidden_unicode.hidden_error !hidden_report error)
  | Ok output -> Ok (Hidden_unicode.with_hidden_report !hidden_report output)

let execute_delete_raw ~root arguments =
  let* target = target_enum ["long_term"; "daily"; "note"; "subject"] arguments in
  let* () =
    match Util.field "confirm" arguments with
    | Some (`Bool true) -> Ok ()
    | Some (`Bool false) | None -> Error "confirm must be true to delete memory"
    | Some _ -> Error "confirm must be a boolean"
  in
  let* relative = memory_target arguments target in
  let* root = ensure_target_root ~create:false root target in
  let* path, _, _ = resolve_existing root relative in
  with_memory_target_lock path (fun () ->
    let* path, _, _ = resolve_existing root relative in
    let* () =
      try
        Unix.unlink path;
        Ok ()
      with
      | Unix.Unix_error (error, operation, argument) ->
        Error (relative ^ ": " ^ unix_error operation argument error)
      | Sys_error message -> Error message
    in
    success
      (Printf.sprintf "deleted %s\n" (display_relative target relative)))

let execute_delete ~root arguments =
  let arguments, report = Hidden_unicode.clean_json arguments in
  match execute_delete_raw ~root arguments with
  | Error error -> Error (Hidden_unicode.hidden_error report error)
  | Ok output -> Ok (Hidden_unicode.with_hidden_report report output)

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

let execute_search_raw ~root arguments =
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
  let* root = ensure_root ~create:true root in
  let* files, collection_bounded =
    collect_files ~include_symlinks:true ~root ~relative:"" ~recursive:true
      ~max_files:max_search_files
      ~predicate:(fun name -> Filename.check_suffix name ".md")
  in
  let bounded = ref collection_bounded in
  let diagnostics = ref [] in
  let matches = ref [] in
  let files_read = ref 0 in
  let bytes_read = ref 0 in
  let rec search = function
    | [] -> Ok ()
    | relative :: rest ->
      if !files_read >= max_search_files || !bytes_read >= max_search_bytes then (
        bounded := true;
        search rest)
      else
        (* Collection and reading are separate filesystem passes. Re-resolve
           each candidate immediately before reading and read the resolved
           path. Cooperating writers use atomic rename; an untrusted writer
           can still replace a path after realpath, so this narrows but does
           not eliminate the TOCTOU window. *)
        try
          match resolve_existing root relative with
          | Error error ->
            diagnostics := error :: !diagnostics;
            search rest
          | Ok (resolved, _, size) ->
            if size > max_file_bytes
               || !bytes_read + size > max_search_bytes
            then (
              bounded := true;
              diagnostics :=
                (relative ^ ": skipped by search size bound") :: !diagnostics;
              search rest)
            else (
              files_read := !files_read + 1;
              match Util.read_text ~max_bytes:max_file_bytes resolved with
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

let execute_search ~root arguments =
  let arguments, report = Hidden_unicode.clean_json arguments in
  match execute_search_raw ~root arguments with
  | Error error -> Error (Hidden_unicode.hidden_error report error)
  | Ok output -> Ok (Hidden_unicode.with_hidden_report report output)
