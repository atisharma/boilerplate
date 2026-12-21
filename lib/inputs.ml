let ( let* ) = Result.bind

let max_file_bytes = 16 * 1024 * 1024

let read_text path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let length = in_channel_length channel in
        if length > max_file_bytes then Error "file exceeds 16 MiB"
        else Ok (really_input_string channel length))
  with Sys_error message -> Error message

let valid_name name =
  let length = String.length name in
  let rec check index =
    if index = length then true
    else
      match name.[index] with
      | '/' | '\\' -> false
      | _ -> check (index + 1)
  in
  length > 0 && name <> "." && name <> ".." && check 0

let canonical_directory path =
  try
    let resolved = Unix.realpath path in
    if not (Sys.is_directory resolved) then Error "path is not a directory"
    else Ok resolved
  with Unix.Unix_error (error, _, _) ->
    Error ("cannot resolve directory: " ^ Unix.error_message error)

let canonical_file path =
  try
    let resolved = Unix.realpath path in
    if (Unix.lstat resolved).Unix.st_kind <> Unix.S_REG then
      Error "path is not a regular file"
    else Ok resolved
  with
  | Unix.Unix_error (error, _, _) ->
    Error ("cannot resolve file: " ^ Unix.error_message error)
  | Sys_error message -> Error message

let has_prefix prefix value =
  let length = String.length prefix in
  length <= String.length value && String.sub value 0 length = prefix

let regular_file path =
  try (Unix.lstat path).Unix.st_kind = Unix.S_REG with Unix.Unix_error _ -> false

let skill_file root name =
  let path = Filename.concat root name in
  let skill = Filename.concat path "SKILL.md" in
  (Unix.lstat path).Unix.st_kind = Unix.S_DIR && regular_file skill

let list_skills ~root =
  let* root = canonical_directory root in
  try
    let entries = Sys.readdir root in
    let names =
      Array.to_list entries
      |> List.filter (fun name ->
             try skill_file root name with Unix.Unix_error _ -> false)
      |> List.sort String.compare
    in
    Ok names
  with Sys_error message -> Error message

let read_skill ~root ~name =
  if not (valid_name name) then Error "invalid skill name"
  else
    let* root = canonical_directory root in
    let path = Filename.concat root (Filename.concat name "SKILL.md") in
    let* resolved = canonical_file path in
    if has_prefix (root ^ "/") resolved then read_text resolved
    else Error "skill path escapes the skills root"

let valid_relative_parts parts =
  let rec check = function
    | [] -> true
    | "." :: rest -> check rest
    | ".." :: _ -> false
    | _ :: rest -> check rest
  in
  check parts

let read_memory ~root ~relative_path =
  if not (Filename.is_relative relative_path) then Error "memory path must be relative"
  else if not (valid_relative_parts (String.split_on_char '/' relative_path)) then
    Error "memory path contains traversal"
  else
    let* root = canonical_directory root in
    let path = Filename.concat root relative_path in
    let* resolved = canonical_file path in
    if resolved <> root && has_prefix (root ^ "/") resolved then read_text resolved
    else Error "memory path escapes the memory root"
