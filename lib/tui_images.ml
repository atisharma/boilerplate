let max_file_bytes = 5 * 1024 * 1024
let max_images = 8
let max_total_bytes = 16 * 1024 * 1024

type image = {
  path : string;
  mime_type : string;
  data : string;
  size : int;
}

type t = image list

let empty = []
let clear = []
let is_empty images = images = []
let count images = List.length images
let total_bytes images = List.fold_left (fun total image -> total + image.size) 0 images

let alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64 bytes =
  let length = Bytes.length bytes in
  let buffer = Buffer.create ((length + 2) / 3 * 4) in
  let add index = Buffer.add_char buffer alphabet.[index] in
  let rec loop offset =
    if offset < length then (
      let remaining = length - offset in
      let a = Char.code (Bytes.get bytes offset) in
      let b = if remaining > 1 then Char.code (Bytes.get bytes (offset + 1)) else 0 in
      let c = if remaining > 2 then Char.code (Bytes.get bytes (offset + 2)) else 0 in
      add (a lsr 2);
      add (((a land 3) lsl 4) lor (b lsr 4));
      if remaining > 1 then add (((b land 15) lsl 2) lor (c lsr 6))
      else Buffer.add_char buffer '=';
      if remaining > 2 then add (c land 63) else Buffer.add_char buffer '=';
      loop (offset + 3))
  in
  loop 0;
  Buffer.contents buffer

let starts bytes prefix =
  let prefix = Bytes.of_string prefix in
  let rec loop index =
    index = Bytes.length prefix
    || (index < Bytes.length bytes
        && Bytes.get bytes index = Bytes.get prefix index && loop (index + 1))
  in
  Bytes.length bytes >= Bytes.length prefix && loop 0

let mime_type bytes =
  if starts bytes "\137PNG\013\010\026\010" then Some "image/png"
  else if starts bytes "\255\216\255" then Some "image/jpeg"
  else if starts bytes "GIF87a" || starts bytes "GIF89a" then Some "image/gif"
  else if starts bytes "RIFF"
          && Bytes.length bytes >= 12
          && Bytes.sub bytes 8 4 |> Bytes.to_string = "WEBP"
  then Some "image/webp"
  else None

let read_bounded fd size =
  let bytes = Bytes.create size in
  let rec read offset =
    if offset = size then Ok ()
    else
      try
        let count = Unix.read fd bytes offset (size - offset) in
        if count = 0 then Error "image changed while being read"
        else read (offset + count)
      with Unix.Unix_error (Unix.EINTR, _, _) -> read offset
  in
  match read 0 with
  | Error error -> Error error
  | Ok () -> (
    let extra = Bytes.create 1 in
    let rec read_extra () =
      try Unix.read fd extra 0 1 with
      | Unix.Unix_error (Unix.EINTR, _, _) -> read_extra ()
    in
    let count = read_extra () in
    if count = 0 then Ok bytes else Error "image exceeds the size limit")

let load path =
  try
    let status = Unix.lstat path in
    if status.Unix.st_kind <> Unix.S_REG then
      Error ("image is not a regular file: " ^ path)
    else if status.Unix.st_size <= 0 then Error ("image is empty: " ^ path)
    else if status.Unix.st_size > max_file_bytes then
      Error (Printf.sprintf "image exceeds %d bytes: %s" max_file_bytes path)
    else
      let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          let size = (Unix.fstat fd).Unix.st_size in
          if size <= 0 || size > max_file_bytes then
            Error ("image exceeds the size limit: " ^ path)
          else
            match read_bounded fd size with
            | Error error -> Error (path ^ ": " ^ error)
            | Ok bytes -> (
              match mime_type bytes with
              | None -> Error ("unsupported image format: " ^ path)
              | Some mime ->
                Ok
                  { path;
                    mime_type = mime;
                    data = base64 bytes;
                    size }) )
  with
  | Unix.Unix_error (error, _, _) ->
    Error (Printf.sprintf "%s: %s" path (Unix.error_message error))
  | Sys_error message -> Error message

let stage_with loader images paths =
  if List.length images + List.length paths > max_images then
    Error (Printf.sprintf "at most %d pending images are allowed" max_images)
  else
    let rec load_all acc = function
      | [] -> Ok (List.rev acc)
      | path :: rest -> (
        match loader path with
        | Error error -> Error error
        | Ok image -> load_all (image :: acc) rest)
    in
    match load_all [] paths with
    | Error error -> Error error
    | Ok loaded ->
      if total_bytes images + List.fold_left (fun n image -> n + image.size) 0 loaded
         > max_total_bytes
      then Error (Printf.sprintf "pending images exceed %d bytes" max_total_bytes)
      else Ok (images @ loaded)

let stage images paths = stage_with load images paths

let path_within root path =
  let prefix = if root = "/" then "/" else root ^ "/" in
  path = root
  || (String.length path >= String.length prefix
      && String.sub path 0 (String.length prefix) = prefix)

let resolve_path ~root path =
  if path = "" || String.contains path '\000' then
    Error "image path must not be empty or contain NUL"
  else
    try
      let root = Unix.realpath root in
      let candidate =
        if Filename.is_relative path then Filename.concat root path else path
      in
      let resolved = Unix.realpath candidate in
      if not (path_within root resolved) then Error (path ^ " escapes its root")
      else Ok resolved
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error
        (Printf.sprintf "%s %s: %s" operation argument (Unix.error_message error))
    | Sys_error message -> Error message

let stage_at ~root images paths =
  let load_at path =
    match resolve_path ~root path with
    | Error error -> Error error
    | Ok resolved -> (
      match load resolved with
      | Error error -> Error error
      | Ok image -> Ok { image with path })
  in
  stage_with load_at images paths

let merge left right =
  if List.length left + List.length right > max_images then
    Error (Printf.sprintf "at most %d pending images are allowed" max_images)
  else if total_bytes left + total_bytes right > max_total_bytes then
    Error (Printf.sprintf "pending images exceed %d bytes" max_total_bytes)
  else Ok (left @ right)

let list_text images =
  if images = [] then "no pending images"
  else
    List.map
      (fun image ->
        Printf.sprintf "%s (%s, %d bytes)" image.path image.mime_type image.size)
      images
    |> String.concat "\n"

let to_json images =
  `List
    (List.map
       (fun image ->
         `Assoc
           ["type", `String "image"; "data", `String image.data;
            "mimeType", `String image.mime_type])
       images)
