let ( let* ) = Result.bind

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with
  | Some (`String value) -> Some value
  | _ -> None

let line_count text =
  if text = "" then 0
  else
    let newlines =
      String.fold_left
        (fun count character -> if character = '\n' then count + 1 else count)
        0 text
    in
    newlines + if text.[String.length text - 1] = '\n' then 0 else 1

let utf8_continuation text index =
  Char.code text.[index] land 0xc0 = 0x80

let utf8_length text =
  let length = String.length text in
  let rec loop index count =
    if index >= length then count
    else
      loop (index + 1)
        (count + if utf8_continuation text index then 0 else 1)
  in
  loop 0 0

let utf8_prefix text count =
  let length = String.length text in
  if count <= 0 then ""
  else
    let rec loop index seen =
      if index >= length then length
      else if utf8_continuation text index then loop (index + 1) seen
      else if seen = count then index
      else loop (index + 1) (seen + 1)
    in
    String.sub text 0 (loop 0 0)

let utf8_suffix text count =
  if count <= 0 then ""
  else
    let length = String.length text in
    let rec skip_continuations index =
      if index >= 0 && utf8_continuation text index then
        skip_continuations (index - 1)
      else index
    in
    let rec loop index remaining =
      if index < 0 then 0
      else
        let index = skip_continuations index in
        if index < 0 then 0
        else if remaining <= 1 then index
        else loop (index - 1) (remaining - 1)
    in
    let start = loop (length - 1) count in
    String.sub text start (length - start)

let clip_utf8 text limit =
  if limit <= 0 then ""
  else if utf8_length text <= limit then text
  else if limit <= 3 then utf8_prefix "..." limit
  else utf8_prefix text (limit - 3) ^ "..."

let read_text ?max_bytes ?max_message path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let length = in_channel_length channel in
        match max_bytes with
        | Some limit when length > limit ->
          Error
            (match max_message with
             | Some message -> message
             | None -> Printf.sprintf "%s exceeds %d bytes" path limit)
        | _ -> Ok (really_input_string channel length))
  with Sys_error message -> Error message | End_of_file -> Error "unexpected end of file"

let write_text ?chmod path text =
  try
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out channel)
      (fun () -> output_string channel text);
    (match chmod with Some mode -> Unix.chmod path mode | None -> ());
    Ok ()
  with
  | Sys_error message -> Error message
  | Unix.Unix_error (error, operation, argument) ->
    Error
      (Printf.sprintf "%s: %s %s: %s" path operation argument
         (Unix.error_message error))

let temp_file prefix suffix =
  try Ok (Filename.temp_file prefix suffix) with Sys_error message -> Error message

let timeout_seconds ~env ~default =
  match Sys.getenv_opt env with
  | None -> Ok default
  | Some value -> (
    match int_of_string_opt value with
    | Some seconds when seconds > 0 -> Ok seconds
    | _ -> Error (env ^ " must be a positive integer"))

let bash_argv command =
  ["/usr/bin/env"; "-u"; "BASH_ENV"; "/bin/bash"; "--noprofile";
   "--norc"; "-c"; command]

let validate_executable ~label path =
  if Filename.is_relative path || not (Sys.file_exists path) then
    Error (label ^ " must be an absolute existing executable")
  else
    let* resolved =
      try Ok (Unix.realpath path) with Unix.Unix_error (error, _, _) ->
        Error (label ^ " cannot be resolved: " ^ Unix.error_message error)
    in
    if (Unix.lstat resolved).Unix.st_kind <> Unix.S_REG then
      Error (label ^ " must resolve to a regular executable file")
    else
      try
        Unix.access resolved [Unix.X_OK];
        Ok path
      with Unix.Unix_error (error, _, _) ->
        Error (label ^ " is not runnable: " ^ Unix.error_message error)
