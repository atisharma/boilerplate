let ( let* ) = Result.bind

let max_slug_length = 80
let hash_length = 8

let slugify path =
  let buffer = Buffer.create max_slug_length in
  let add_dash () =
    if Buffer.length buffer > 0 && Buffer.length buffer < max_slug_length then (
      let current = Buffer.contents buffer in
      if current.[String.length current - 1] <> '-' then Buffer.add_char buffer '-')
  in
  String.iter
    (fun character ->
      match Char.lowercase_ascii character with
      | ('a' .. 'z' | '0' .. '9') as accepted ->
        if Buffer.length buffer < max_slug_length then
          Buffer.add_char buffer accepted
      | _ -> add_dash ())
    path;
  let slug = Buffer.contents buffer in
  let rec trimmed_length length =
    if length > 0 && slug.[length - 1] = '-' then trimmed_length (length - 1)
    else length
  in
  let slug = String.sub slug 0 (trimmed_length (String.length slug)) in
  if slug = "" then "root" else slug

let short_hash path =
  let digest = Digest.to_hex (Digest.string path) in
  String.sub digest 0 hash_length

let of_canonical_path path =
  Printf.sprintf "%s-%s" (slugify path) (short_hash path)

let of_directory path =
  let* canonical = Project.canonical_directory path in
  Ok (of_canonical_path canonical)
