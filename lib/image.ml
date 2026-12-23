let ( let* ) = Result.bind

type t = {
  mime_type : string;
  data : string;
  byte_size : int;
}

let max_raw_bytes = 4 * 1024 * 1024
let max_base64_bytes = 5_592_408
let max_images_per_message = 4
let max_images_per_request = 8
let supported_mime_types = ["image/png"; "image/jpeg"; "image/webp"; "image/gif"]

let base64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let encode_base64 raw =
  let length = String.length raw in
  let buffer = Buffer.create (4 * ((length + 2) / 3)) in
  let add index =
    if index < length then Char.code raw.[index] else 0
  in
  let rec loop offset =
    if offset < length then (
      let remaining = length - offset in
      let a = add offset in
      let b = add (offset + 1) in
      let c = add (offset + 2) in
      let value = (a lsl 16) lor (b lsl 8) lor c in
      Buffer.add_char buffer base64_alphabet.[(value lsr 18) land 63];
      Buffer.add_char buffer base64_alphabet.[(value lsr 12) land 63];
      Buffer.add_char buffer
        (if remaining > 1 then base64_alphabet.[(value lsr 6) land 63] else '=');
      Buffer.add_char buffer
        (if remaining > 2 then base64_alphabet.[value land 63] else '=');
      loop (offset + 3))
  in
  loop 0;
  Buffer.contents buffer

let base64_value = function
  | 'A' .. 'Z' as c -> Some (Char.code c - Char.code 'A')
  | 'a' .. 'z' as c -> Some (Char.code c - Char.code 'a' + 26)
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0' + 52)
  | '+' -> Some 62
  | '/' -> Some 63
  | _ -> None

let decode_base64 text =
  let length = String.length text in
  if length = 0 then Error "image base64 data must not be empty"
  else if length > max_base64_bytes then
    Error (Printf.sprintf "image base64 data exceeds %d bytes" max_base64_bytes)
  else if length mod 4 <> 0 then Error "image base64 data length must be a multiple of four"
  else
    let padding =
      if length > 0 && text.[length - 1] = '=' then
        if length > 1 && text.[length - 2] = '=' then 2 else 1
      else 0
    in
    let data_length = length - padding in
    let rec validate_characters index =
      if index >= data_length then Ok ()
      else if text.[index] = '=' then Error "image base64 padding is only allowed at the end"
      else if base64_value text.[index] = None then
        Error "image base64 data contains an invalid character"
      else validate_characters (index + 1)
    in
    let* () = validate_characters 0 in
    let rec validate_padding index =
      if index >= length then Ok ()
      else if text.[index] <> '=' then Error "image base64 padding is malformed"
      else validate_padding (index + 1)
    in
    let* () = validate_padding data_length in
    let decoded_length = (length / 4) * 3 - padding in
    if decoded_length <= 0 then Error "image base64 data decodes to an empty value"
    else if decoded_length > max_raw_bytes then
      Error (Printf.sprintf "image exceeds %d raw bytes" max_raw_bytes)
    else
      let buffer = Buffer.create decoded_length in
      let sextet index =
        if index >= data_length then 0
        else Option.get (base64_value text.[index])
      in
      let rec loop offset =
        if offset < length then (
          let a = sextet offset in
          let b = sextet (offset + 1) in
          let c = sextet (offset + 2) in
          let d = sextet (offset + 3) in
          let value = (a lsl 18) lor (b lsl 12) lor (c lsl 6) lor d in
          Buffer.add_char buffer (Char.chr ((value lsr 16) land 255));
          if offset + 4 < length || padding < 2 then
            Buffer.add_char buffer (Char.chr ((value lsr 8) land 255));
          if offset + 4 < length || padding = 0 then
            Buffer.add_char buffer (Char.chr (value land 255));
          loop (offset + 4))
      in
      loop 0;
      let raw = Buffer.contents buffer in
      if String.length raw <> decoded_length then Error "image base64 data decoded incorrectly"
      else if encode_base64 raw <> text then Error "image base64 data is not canonical"
      else Ok raw

let starts_with prefix value =
  let length = String.length prefix in
  length <= String.length value && String.sub value 0 length = prefix

let sniff_mime raw =
  let length = String.length raw in
  if length = 0 then Error "image data must not be empty"
  else if length > max_raw_bytes then
    Error (Printf.sprintf "image exceeds %d raw bytes" max_raw_bytes)
  else if starts_with "\137PNG\013\010\026\010" raw then Ok "image/png"
  else if starts_with "\255\216\255" raw then Ok "image/jpeg"
  else if length >= 12 && starts_with "RIFF" raw
          && String.sub raw 8 4 = "WEBP" then Ok "image/webp"
  else if starts_with "GIF87a" raw || starts_with "GIF89a" raw then Ok "image/gif"
  else Error "unsupported image format; expected PNG, JPEG, WebP, or GIF"

let validate ~mime_type ~data =
  if not (List.mem mime_type supported_mime_types) then
    Error ("unsupported image MIME type: " ^ mime_type)
  else
    let* raw = decode_base64 data in
    let* sniffed = sniff_mime raw in
    if sniffed <> mime_type then
      Error (Printf.sprintf "image MIME type %s does not match sniffed type %s"
               mime_type sniffed)
    else Ok { mime_type; data; byte_size = String.length raw }

let of_json json =
  match json with
  | `Assoc fields ->
    if List.exists (fun (name, _) -> not (List.mem name ["type"; "mimeType"; "data"])) fields then
      Error "image content has unknown fields"
    else
      let* () =
        match List.assoc_opt "type" fields with
        | Some (`String "image") -> Ok ()
        | _ -> Error "image content requires type=image"
      in
      let* mime_type =
        match List.assoc_opt "mimeType" fields with
        | Some (`String value) -> Ok value
        | _ -> Error "image content requires a string mimeType"
      in
      let* data =
        match List.assoc_opt "data" fields with
        | Some (`String value) -> Ok value
        | _ -> Error "image content requires string data"
      in
      validate ~mime_type ~data
  | _ -> Error "image content must be an object"

let to_json image =
  `Assoc
    ["type", `String "image"; "mimeType", `String image.mime_type;
     "data", `String image.data]

let placeholder image =
  Printf.sprintf "[image: %s, %d bytes]" image.mime_type image.byte_size

let data_uri image = "data:" ^ image.mime_type ^ ";base64," ^ image.data

let make_user_content ~text images =
  if images = [] then `String text
  else
    let text_block =
      if text = "" then [] else [`Assoc ["type", `String "text"; "text", `String text]]
    in
    `List (text_block @ List.map to_json images)

let rec validate_blocks count = function
  | [] -> Ok count
  | block :: rest -> (
    match Util.field "type" block with
    | Some (`String "image") -> (
      match of_json block with
      | Error error -> Error error
      | Ok _ ->
        let count = count + 1 in
        if count > max_images_per_message then
          Error (Printf.sprintf "a message exceeds %d images" max_images_per_message)
        else validate_blocks count rest)
    | _ -> validate_blocks count rest)

let validate_content content =
  match content with
  | `String _ -> Ok 0
  | `List blocks -> validate_blocks 0 blocks
  | _ -> Error "message content must be a string or an array"

let rec contains_image_value json =
  match json with
  | `Assoc fields ->
    if Util.string_field "type" json = Some "image" then true
    else List.exists (fun (_, value) -> contains_image_value value) fields
  | `List values -> List.exists contains_image_value values
  | _ -> false

let has_nested_image_block block =
  match Util.field "type" block with
  | Some (`String "image") -> false
  | _ -> contains_image_value block

let validate_message_content ~role content =
  let* count = validate_content content in
  match content with
  | `List blocks ->
    if role <> "user" && contains_image_value content then
      Error "image content is only supported in user messages"
    else if role = "user" && List.exists has_nested_image_block blocks then
      Error "image content blocks must be top-level content blocks"
    else Ok count
  | _ -> Ok count

let validate_custom_content content =
  match content with
  | `List _ -> (
    match validate_message_content ~role:"user" content with
    | Error error -> Error error
    | Ok count ->
      if count > 0 || contains_image_value content then
        Error "image content is not allowed in custom messages"
      else Ok 0)
  | _ when contains_image_value content ->
    Error "image content must use a content array"
  | _ -> Ok 0

let validate_request ~supports_images messages =
  let rec loop total = function
    | [] -> Ok total
    | (role, content) :: rest -> (
      match validate_message_content ~role content with
      | Error error -> Error error
      | Ok count ->
        let total = total + count in
        if total > max_images_per_request then
          Error (Printf.sprintf "a request exceeds %d images" max_images_per_request)
        else loop total rest)
  in
  let* total = loop 0 messages in
  if total > 0 && not supports_images then Error "selected model does not support image input"
  else Ok ()

let api_block block =
  match Util.field "type" block with
  | Some (`String "image") -> (
    match of_json block with
    | Error error -> Error error
    | Ok image ->
      Ok
        (`Assoc
          ["type", `String "image_url";
           "image_url", `Assoc ["url", `String (data_uri image)]]))
  | _ -> Ok block

let api_user_content content =
  let* count = validate_message_content ~role:"user" content in
  match content with
  | `String _ -> Ok (content, count)
  | `List blocks ->
    let rec loop acc = function
      | [] -> Ok (`List (List.rev acc), count)
      | block :: rest -> (
        match api_block block with
        | Error error -> Error error
        | Ok mapped -> loop (mapped :: acc) rest)
    in
    loop [] blocks
  | _ -> Ok (content, count)

let rec safe_json json =
  match json with
  | `Assoc fields ->
    if Util.string_field "type" json = Some "image" then safe_image_block json
    else `Assoc (List.map (fun (name, value) -> name, safe_json value) fields)
  | `List values -> `List (List.map safe_json values)
  | _ -> json

and safe_image_block block =
  match of_json block with
  | Ok image ->
    `Assoc ["type", `String "text"; "text", `String (placeholder image)]
  | Error _ ->
    `Assoc ["type", `String "text"; "text", `String "[image: invalid]"]

let safe_content = safe_json

let path_within root path =
  let prefix = if root = "/" then "/" else root ^ "/" in
  path = root
  || (String.length path >= String.length prefix
      && String.sub path 0 (String.length prefix) = prefix)

let validate_relative_path path =
  if path = "" || not (Filename.is_relative path) || String.contains path '\000' then
    Error "image path must be a non-empty relative path"
  else
    let rec check = function
      | [] -> Ok ()
      | ".." :: _ -> Error "image path contains traversal"
      | _ :: rest -> check rest
    in
    check (String.split_on_char '/' path)

let unix_error operation argument error =
  Printf.sprintf "%s %s: %s" operation argument (Unix.error_message error)

let read_regular_fd fd =
  let buffer = Bytes.create 4096 in
  let contents = Buffer.create 4096 in
  let rec loop total =
    if total > max_raw_bytes then
      Error (Printf.sprintf "image exceeds %d raw bytes" max_raw_bytes)
    else
      match Unix.read fd buffer 0 (Bytes.length buffer) with
      | 0 -> Ok (Buffer.contents contents)
      | count when total + count > max_raw_bytes ->
        Error (Printf.sprintf "image exceeds %d raw bytes" max_raw_bytes)
      | count ->
        Buffer.add_subbytes contents buffer 0 count;
        loop (total + count)
  in
  loop 0

let load_path ?exclude ~root ~relative_only path =
  let validated =
    if relative_only then validate_relative_path path
    else if path = "" || String.contains path '\000' then
      Error "image path must not be empty or contain NUL"
    else Ok ()
  in
  Result.bind validated (fun () ->
       try
         let root = Unix.realpath root in
         if (Unix.lstat root).Unix.st_kind <> Unix.S_DIR then
           Error (root ^ " is not a directory")
         else
           let candidate =
             if Filename.is_relative path then Filename.concat root path else path
           in
           let resolved = Unix.realpath candidate in
           let* () =
             if not (path_within root resolved) then
               Error "image path escapes its root"
             else
               match exclude with
               | None -> Ok ()
               | Some excluded ->
                 let excluded = Unix.realpath excluded in
                 if path_within excluded resolved then
                   Error "image path is inside the session directory"
                 else Ok ()
           in
           let fd = Unix.openfile resolved [Unix.O_RDONLY] 0 in
             Fun.protect
               ~finally:(fun () -> Unix.close fd)
               (fun () ->
                 let stats = Unix.fstat fd in
                 if stats.Unix.st_kind <> Unix.S_REG then Error "image path is not a regular file"
                 else if stats.Unix.st_size > max_raw_bytes then
                   Error (Printf.sprintf "image exceeds %d raw bytes" max_raw_bytes)
                 else
                   let* raw = read_regular_fd fd in
                   let* mime_type = sniff_mime raw in
                   Ok
                     { mime_type; data = encode_base64 raw;
                       byte_size = String.length raw })
       with
       | Unix.Unix_error (error, operation, argument) ->
         Error (unix_error operation argument error)
       | Sys_error message -> Error message)
