let ( let* ) = Result.bind

let default_directory () =
  let base =
    match Sys.getenv_opt "XDG_CACHE_HOME" with
    | Some path when path <> "" && not (Filename.is_relative path) -> Some path
    | _ -> (
      match Sys.getenv_opt "HOME" with
      | Some home when home <> "" && not (Filename.is_relative home) ->
        Some (Filename.concat home ".cache")
      | _ -> None)
  in
  match base with
  | Some base -> Ok (Filename.concat base "boilerplate/search")
  | None ->
    Error
      "search cache directory is unset; set search.cache_dir, \
       BOILERPLATE_SEARCH_CACHE, XDG_CACHE_HOME, or HOME"

let directory () =
  match Sys.getenv_opt "BOILERPLATE_SEARCH_CACHE" with
  | Some path when path <> "" -> Ok path
  | _ -> default_directory ()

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
  let value = Hidden_unicode.strip value in
  let text = Hidden_unicode.strip text in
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
      try Ok (Filename.temp_file ~temp_dir:directory "boilerplate-cache" ".tmp") with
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

let is_continuation c = Char.code c land 0xc0 = 0x80

let rec safe_cut text index =
  if index <= 0 then 0
  else if index >= String.length text then String.length text
  else if is_continuation text.[index] then safe_cut text (index - 1)
  else index

let truncate_text text limit =
  if String.length text <= limit then text
  else String.sub text 0 (safe_cut text limit)

let max_entries_per_kind = 64

let prune_kind keep entries =
  let sorted =
    List.sort
      (fun (left, left_time) (right, right_time) ->
        let order = Stdlib.compare left_time right_time in
        if order <> 0 then order else Stdlib.compare left right)
      entries
  in
  let rec remove_old count = function
    | [] -> ()
    | (path, _) :: rest when count > keep ->
      (try Sys.remove path with Sys_error _ | Unix.Unix_error _ -> ());
      remove_old (count - 1) rest
    | _ -> ()
  in
  remove_old (List.length sorted) sorted

(* Pruning is best-effort. lstat keeps symlinks out of the retention set,
   and unreadable or malformed entries are skipped without aborting the rest. *)
let prune_cache directory =
  try
    let entries =
      Sys.readdir directory |> Array.to_list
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
                     | Some (`String (("fetch" | "search") as kind)) ->
                       Some (kind, (path, stats.Unix.st_mtime))
                     | _ -> None)
                   | _ -> None)
             with _ -> None)
    in
    let of_kind kind =
      List.filter_map
        (fun (entry_kind, entry) ->
          if entry_kind = kind then Some entry else None)
        entries
    in
    prune_kind max_entries_per_kind (of_kind "fetch");
    prune_kind max_entries_per_kind (of_kind "search")
  with _ -> ()

let save_search ~query ~text =
  let* directory = directory () in
  let* () = ensure_directory directory in
  let* id = save "search" "query" query text in
  prune_cache directory;
  Ok id

let save_fetch ~url ~text =
  let text = Hidden_unicode.strip text in
  let* directory = directory () in
  let* () = ensure_directory directory in
  let* id = save "fetch" "url" url (truncate_text text 500000) in
  prune_cache directory;
  Ok id

let read_entry id =
  if not (valid_id id) then Error "invalid cache ID"
  else
    let* directory = directory () in
    let path = path_for directory id in
    let* text = Util.read_text path in
    let* document =
      try Ok (Yojson.Basic.from_string text) with Yojson.Json_error message ->
        let _, report = Hidden_unicode.clean ~coordinate:"cache-file" text in
        Error (Hidden_unicode.append_summary (Hidden_unicode.strip message) report)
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

let load_with_report kind id =
  let* fields = read_entry id in
  let* actual_kind, content, fields = entry_text ~id fields in
  if actual_kind <> kind then Error "cache entry kind, ID, or text is invalid"
  else
    let content, report = Hidden_unicode.clean ~coordinate:"retained-content" content in
    match kind, List.assoc_opt "query" fields, List.assoc_opt "url" fields with
    | "search", Some (`String _), _ -> Ok (content, report)
    | "fetch", _, Some (`String _) -> Ok (content, report)
    | _ -> Error "cache entry metadata is invalid"

let load_retained_with_report ~id =
  let* fields = read_entry id in
  let* kind, content, fields = entry_text ~id fields in
  let content, report = Hidden_unicode.clean ~coordinate:"retained-content" content in
  match kind, List.assoc_opt "query" fields, List.assoc_opt "url" fields with
  | "search", Some (`String _), _ -> Ok (content, report)
  | "fetch", _, Some (`String _) -> Ok (content, report)
  | ("search" | "fetch"), _, _ -> Error "cache entry metadata is invalid"
  | _ -> Error "cache entry kind, ID, or text is invalid"

let load kind id = Result.map fst (load_with_report kind id)
let load_retained ~id = Result.map fst (load_retained_with_report ~id)
let load_search ~id = load "search" id
let load_fetch ~id = load "fetch" id
let load_search_with_report ~id = load_with_report "search" id
let load_fetch_with_report ~id = load_with_report "fetch" id

let rec safe_index text index =
  if index <= 0 then 0
  else if index >= String.length text then String.length text
  else if is_continuation text.[index] then safe_index text (index - 1)
  else index

let slice ~text ~offset ~limit =
  let text = Hidden_unicode.strip text in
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

let escape_snippet text =
  let buffer = Buffer.create (String.length text) in
  String.iter
    (fun character ->
      match character with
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

let max_find_matches = 50
let max_find_output_bytes = 65_536
let find_body_limit = max_find_output_bytes - 512
let max_matched_snippet_bytes = 200
let max_context_bytes = 700

let matches_at text pattern index =
  let pattern_length = String.length pattern in
  let rec loop position =
    if position = pattern_length then true
    else if String.get text (index + position) <> String.get pattern position then
      false
    else loop (position + 1)
  in
  loop 0

let utf8_start_at_or_after text index =
  let length = String.length text in
  let rec loop position =
    if position >= length then length
    else if is_continuation text.[position] then loop (position + 1)
    else position
  in
  loop (max 0 index)

let format_occurrence ~text ~needle_length ~index (byte_index, character_index) =
  let snippet_end =
    if needle_length <= max_matched_snippet_bytes then byte_index + needle_length
    else max byte_index (safe_index text (byte_index + max_matched_snippet_bytes))
  in
  let matched = String.sub text byte_index (snippet_end - byte_index) in
  let matched_suffix =
    if needle_length <= max_matched_snippet_bytes then "" else "..."
  in
  let requested_start = max 0 (byte_index - 200) in
  let context_start =
    min byte_index (utf8_start_at_or_after text requested_start)
  in
  let desired_end =
    safe_index text
      (min (String.length text) (byte_index + needle_length + 500))
  in
  let capped_end =
    safe_index text
      (min (String.length text) (context_start + max_context_bytes))
  in
  let context_end = max context_start (min desired_end capped_end) in
  let context = String.sub text context_start (context_end - context_start) in
  let prefix = if context_start > 0 then "..." else "" in
  let suffix = if context_end < String.length text then "..." else "" in
  Printf.sprintf "[%d] position %d: %s%s\n    context: %s%s%s" index
    character_index (escape_snippet matched) matched_suffix prefix
    (escape_snippet context) suffix

(* Search every occurrence without materialising the full match set. Positions
   are 0-based Unicode scalar offsets; context and output are bounded. *)
let find ~text ~needle ~case_insensitive ~offset ~limit =
  let text = Hidden_unicode.strip text in
  let needle = Hidden_unicode.strip needle in
  assert (offset >= 0);
  assert (match limit with None -> true | Some value -> value >= 0);
  let needle_length = String.length needle in
  let text_length = String.length text in
  if needle_length = 0 || text_length < needle_length then "Content not found."
  else
    let haystack =
      if case_insensitive then String.lowercase_ascii text else text
    in
    let needle =
      if case_insensitive then String.lowercase_ascii needle else needle
    in
    let allowed =
      match limit with None | Some 0 -> max_int | Some value -> value
    in
    let body = Buffer.create (min find_body_limit 4096) in
    let total = ref 0 in
    let selected = ref 0 in
    let cap_hit = ref false in
    let rec scan index character_index =
      if index + needle_length <= text_length then (
        let matched =
          String.get haystack index = String.get needle 0
          && matches_at haystack needle index
        in
        let next_character_index =
          if is_continuation text.[index] then character_index
          else character_index + 1
        in
        if matched then (
          incr total;
          let match_number = !total in
          if (not !cap_hit) && match_number > offset && !selected < allowed
          then
            if !selected >= max_find_matches then cap_hit := true
            else
              let block =
                format_occurrence ~text ~needle_length ~index:match_number
                  (index, character_index)
              in
              let separator = if !selected = 0 then "" else "\n" in
              let addition =
                String.length separator + String.length block
              in
              if Buffer.length body + addition > find_body_limit then
                cap_hit := true
              else (
                Buffer.add_string body separator;
                Buffer.add_string body block;
                incr selected));
        scan (index + 1) next_character_index)
    in
    scan 0 0;
    let total = !total in
    if total = 0 then "Content not found."
    else if !selected = 0 then
      Printf.sprintf
        "No matches in requested range (offset %d, total %d)." offset total
    else
      let first = offset + 1 in
      let last = offset + !selected in
      let header =
        Printf.sprintf "Showing matches %d-%d of %d." first last total
      in
      let notice =
        if !cap_hit then
          Printf.sprintf
            "\nOutput truncated after match %d of %d; use offset %d to continue."
            last total last
        else ""
      in
      let output =
        header ^ "\n" ^ Buffer.contents body ^ notice
      in
      assert (String.length output <= max_find_output_bytes);
      output
