let ( let* ) = Result.bind

let directory () =
  match Sys.getenv_opt "OCAML_AGENT_SEARCH_CACHE" with
  | Some path when path <> "" -> Ok path
  | _ -> Ok "./search-cache"

let rec ensure_directory path =
  if path = "" || path = "." || path = "/" then Ok ()
  else
    let parent = Filename.dirname path in
    let* () = if parent = path then Ok () else ensure_directory parent in
    try
      Unix.mkdir path 0o755;
      Ok ()
    with
    | Unix.Unix_error (Unix.EEXIST, _, _) ->
      if Sys.is_directory path then Ok ()
      else Error (path ^ " is not a directory")
    | Sys_error message -> Error message
    | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

let random_state = Random.State.make_self_init ()

let new_id () =
  Printf.sprintf "%d-%06x" (int_of_float (Unix.gettimeofday ())) (Random.State.int random_state 0x1000000)

let valid_id id =
  let rec check index =
    if index = String.length id then true
    else
      match id.[index] with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' -> check (index + 1)
      | _ -> false
  in
  id <> "" && check 0

let path_for directory id = Filename.concat directory (id ^ ".json")

let save (kind : string) (key : string) (value : string) (text : string) =
  let* directory = directory () in
  let* () = ensure_directory directory in
  let id = new_id () in
  let path = path_for directory id in
  if Sys.file_exists path then Error "search cache ID collision"
  else
    let json =
      `Assoc ["id", `String id; "kind", `String kind; key, `String value; "text", `String text]
    in
    let* temporary_path =
      try Ok (Filename.temp_file ~temp_dir:directory "ocaml-agent-cache" ".tmp") with
      | Sys_error message -> Error message
    in
    try
      let channel = open_out_bin temporary_path in
      Fun.protect
        ~finally:(fun () -> close_out channel)
        (fun () -> output_string channel (Yojson.Basic.to_string json));
      (* Link publication is atomic and refuses to overwrite an existing ID. *)
      Unix.link temporary_path path;
      (try Sys.remove temporary_path with Sys_error _ -> ());
      Ok id
    with
    | Sys_error message ->
      (try Sys.remove temporary_path with Sys_error _ -> ());
      Error message
    | Unix.Unix_error (Unix.EEXIST, _, _) ->
      (try Sys.remove temporary_path with Sys_error _ -> ());
      Error "search cache ID collision"
    | Unix.Unix_error (error, _, _) ->
      (try Sys.remove temporary_path with Sys_error _ -> ());
      Error (Unix.error_message error)

let save_search ~query ~text = save "search" "query" query text

let is_continuation c = Char.code c land 0xc0 = 0x80

let rec safe_cut text index =
  if index <= 0 then 0
  else if index >= String.length text then String.length text
  else if is_continuation text.[index] then safe_cut text (index - 1)
  else index

let truncate_text text limit =
  if String.length text <= limit then text
  else String.sub text 0 (safe_cut text limit)

(* Pruning is best-effort. lstat keeps symlinks out of the retention set,
   and unreadable or malformed entries are skipped without aborting the rest. *)
let prune_fetch_cache directory =
  try
    let files =
      Sys.readdir directory
      |> Array.to_list
      |> List.filter (fun name -> Filename.check_suffix name ".json")
      |> List.filter_map (fun name ->
             let path = Filename.concat directory name in
             try
               let stats = Unix.lstat path in
               if stats.Unix.st_kind <> Unix.S_REG then None
               else
                 match Util.read_text ~max_bytes:5_242_880 path with
                 | Error _ -> None
                 | Ok text -> (
                   match Yojson.Basic.from_string text with
                   | `Assoc fields -> (
                     match List.assoc_opt "kind" fields with
                     | Some (`String "fetch") -> Some (path, stats.Unix.st_mtime)
                     | _ -> None)
                   | _ -> None)
             with _ -> None)
      |> List.sort (fun (left, left_time) (right, right_time) ->
             let order = Stdlib.compare left_time right_time in
             if order <> 0 then order else Stdlib.compare left right)
    in
    let rec remove_old count = function
      | [] -> ()
      | (path, _) :: rest when count > 64 ->
        (try Sys.remove path with Sys_error _ | Unix.Unix_error _ -> ());
        remove_old (count - 1) rest
      | _ -> ()
    in
    remove_old (List.length files) files
  with _ -> ()

let save_fetch ~url ~text =
  let* directory = directory () in
  let* () = ensure_directory directory in
  let* id = save "fetch" "url" url (truncate_text text 500000) in
  prune_fetch_cache directory;
  Ok id

let read_entry id =
  if not (valid_id id) then Error "invalid cache ID"
  else
    let* directory = directory () in
    let path = path_for directory id in
    let* text = Util.read_text path in
    let* document =
      try Ok (Yojson.Basic.from_string text) with Yojson.Json_error message -> Error message
    in
    match document with
    | `Assoc fields -> Ok fields
    | _ -> Error "cache entry must be an object"

let entry_text ~id fields =
  match
    List.assoc_opt "id" fields, List.assoc_opt "kind" fields,
    List.assoc_opt "text" fields
  with
  | Some (`String actual_id), Some (`String actual_kind), Some (`String content)
    when actual_id = id ->
    Ok (actual_kind, content, fields)
  | _ -> Error "cache entry kind, ID, or text is invalid"

let load kind id =
  let* fields = read_entry id in
  let* actual_kind, content, fields = entry_text ~id fields in
  if actual_kind <> kind then Error "cache entry kind, ID, or text is invalid"
  else
    match kind, List.assoc_opt "query" fields, List.assoc_opt "url" fields with
    | "search", Some (`String _), _ -> Ok content
    | "fetch", _, Some (`String _) -> Ok content
    | _ -> Error "cache entry metadata is invalid"

let load_retained ~id =
  let* fields = read_entry id in
  let* kind, content, fields = entry_text ~id fields in
  match kind, List.assoc_opt "query" fields, List.assoc_opt "url" fields with
  | "search", Some (`String _), _ -> Ok content
  | "fetch", _, Some (`String _) -> Ok content
  | ("search" | "fetch"), _, _ -> Error "cache entry metadata is invalid"
  | _ -> Error "cache entry kind, ID, or text is invalid"

let load_search ~id = load "search" id
let load_fetch ~id = load "fetch" id

let rec safe_index text index =
  if index <= 0 then 0
  else if index >= String.length text then String.length text
  else if is_continuation text.[index] then safe_index text (index - 1)
  else index

let slice ~text ~offset ~limit =
  let start = safe_index text (max 0 offset) in
  let length =
    match limit with
    | Some 0 -> String.length text - start
    | Some limit -> max 0 (min limit (String.length text - start))
    | None -> String.length text - start
  in
  let finish = safe_index text (start + length) in
  String.sub text start (finish - start)

let case_insensitive_of_mode = function
  | None | Some "case-insensitive" -> Ok true
  | Some "exact" -> Ok false
  | Some _ -> Error "findMode must be exact or case-insensitive"

let find ~text ~needle ~case_insensitive ~offset ~limit =
  let window =
    match limit with
    | Some 0 -> slice ~text ~offset ~limit:None
    | _ -> slice ~text ~offset ~limit
  in
  if needle = "" then "Content not found."
  else
    let haystack = if case_insensitive then String.lowercase_ascii window else window in
    let needle = if case_insensitive then String.lowercase_ascii needle else needle in
    let rec search index =
      if index + String.length needle > String.length haystack then None
      else if String.sub haystack index (String.length needle) = needle then Some index
      else search (index + 1)
    in
    match search 0 with
    | None -> "Content not found."
    | Some index ->
      let start = max 0 (index - 200) in
      slice ~text:window ~offset:start ~limit:(Some 700)
