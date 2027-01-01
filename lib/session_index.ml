let ( let* ) = Result.bind

module String_map = Map.Make (String)

exception Busy
exception Db_error of string

type refresh_status = Refreshed | Busy

type refresh_outcome = {
  status : refresh_status;
  diagnostics : string list;
  bounded : bool;
  unicode_diagnostics : string list;
}

type candidate = {
  doc_id : string;
  source_type : string;
  session_id : string option;
  entry_index : int option;
  entry_id : string option;
  workspace_id : string option;
  relative_path : string option;
  line_number : int option;
  ts : string;
  text : string;
  bm25 : float;
}

type session_source = {
  file : Session_source.session_file;
  mtime_text : string;
}

type artifact_source = {
  workspace_id : string;
  relative_path : string;
  path : string;
  size_bytes : int64;
  mtime_text : string;
  inode : int64 option;
  within_bounds : bool;
}

type discovery = {
  root : string;
  sessions : session_source list;
  artifacts : artifact_source list;
  diagnostics : string list;
  bounded : bool;
  unicode_diagnostics : string list ref;
}

type stored_source = {
  path : string;
  kind : string;
  size_bytes : int64;
  mtime : string;
  inode : int64 option;
  offset_bytes : int64;
  entry_count : int;
  error : string option;
  unicode_diagnostics : string list;
}

type statements = {
  insert_doc : Sqlite3.stmt;
  delete_session_docs : Sqlite3.stmt;
  delete_artifact_docs : Sqlite3.stmt;
  upsert_source : Sqlite3.stmt;
  delete_source : Sqlite3.stmt;
}

let schema_version = "4"

let contains_substring text needle =
  let text_length = String.length text in
  let needle_length = String.length needle in
  if needle_length = 0 then true
  else
    let rec loop index =
      if index + needle_length > text_length then false
      else if String.sub text index needle_length = needle then true
      else loop (index + 1)
    in
    loop 0

let busy_message message =
  let lowered = String.lowercase_ascii message in
  contains_substring lowered "database is locked"
  || contains_substring lowered "database table is locked"
  || contains_substring lowered "database is busy"
  || contains_substring lowered "busy"

let raise_rc db = function
  | Sqlite3.Rc.OK | Sqlite3.Rc.DONE | Sqlite3.Rc.ROW -> ()
  | Sqlite3.Rc.BUSY | Sqlite3.Rc.LOCKED -> raise Busy
  | rc -> raise (Db_error (Sqlite3.errmsg db ^ " (" ^ Sqlite3.Rc.to_string rc ^ ")"))

let exec db sql =
  try raise_rc db (Sqlite3.exec db sql)
  with Sqlite3.SqliteError message ->
    if busy_message message then raise Busy else raise (Db_error message)

let prepare db sql =
  try Sqlite3.prepare db sql
  with Sqlite3.SqliteError message ->
    if busy_message message then raise Busy else raise (Db_error message)

let bind_values db stmt values =
  try raise_rc db (Sqlite3.bind_values stmt values)
  with Sqlite3.SqliteError message ->
    if busy_message message then raise Busy else raise (Db_error message)

let reset db stmt =
  try raise_rc db (Sqlite3.reset stmt)
  with Sqlite3.SqliteError message ->
    if busy_message message then raise Busy else raise (Db_error message)

let clear_bindings db stmt =
  try raise_rc db (Sqlite3.clear_bindings stmt)
  with Sqlite3.SqliteError message ->
    if busy_message message then raise Busy else raise (Db_error message)

let step db stmt =
  try
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> true
    | Sqlite3.Rc.DONE -> false
    | rc ->
      raise_rc db rc;
      false
  with Sqlite3.SqliteError message ->
    if busy_message message then raise Busy else raise (Db_error message)

let with_stmt db sql f =
  let stmt = prepare db sql in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.finalize stmt))
    (fun () -> f stmt)

let exec_stmt db stmt values =
  reset db stmt;
  clear_bindings db stmt;
  bind_values db stmt values;
  while step db stmt do () done;
  reset db stmt;
  clear_bindings db stmt

let query_rows db sql values f =
  with_stmt db sql (fun stmt ->
    bind_values db stmt values;
    let rec loop () =
      if step db stmt then (
        f stmt;
        loop ())
    in
    loop ())

let query_one db sql values f =
  with_stmt db sql (fun stmt ->
    bind_values db stmt values;
    if step db stmt then Some (f stmt) else None)

let begin_immediate db = exec db "BEGIN IMMEDIATE"

let commit db = exec db "COMMIT"

let rollback db =
  try ignore (Sqlite3.exec db "ROLLBACK")
  with Sqlite3.SqliteError _ -> ()

let with_transaction db f =
  begin_immediate db;
  try
    let result = f () in
    commit db;
    result
  with exn ->
    rollback db;
    raise exn

let sqlite_version () = Sqlite3.sqlite_version_info ()

let check_fts5 db =
  let available =
    query_one db "SELECT sqlite_compileoption_used('ENABLE_FTS5')" []
      (fun stmt -> Sqlite3.column_int stmt 0)
  in
  match available with
  | Some 1 -> ()
  | _ -> raise (Db_error "libsqlite3 was built without FTS5 support")

let schema_sql =
  {|
CREATE TABLE IF NOT EXISTS documents (
  doc_id        TEXT PRIMARY KEY,
  source_type   TEXT NOT NULL,
  session_id    TEXT,
  entry_index   INTEGER,
  entry_id      TEXT,
  kind          TEXT,
  role          TEXT,
  workspace_id  TEXT,
  relative_path TEXT,
  line_number   INTEGER,
  ts            TEXT NOT NULL,
  text          TEXT NOT NULL
);
CREATE TABLE IF NOT EXISTS sources (
  path         TEXT PRIMARY KEY,
  kind         TEXT NOT NULL,
  size_bytes   INTEGER NOT NULL,
  mtime        TEXT NOT NULL,
  inode        INTEGER,
  offset_bytes INTEGER NOT NULL DEFAULT 0,
  entry_count  INTEGER NOT NULL DEFAULT 0,
  error        TEXT,
  unicode_diagnostics TEXT NOT NULL DEFAULT ''
);
CREATE TABLE IF NOT EXISTS meta (
  key   TEXT PRIMARY KEY,
  value TEXT NOT NULL
);
CREATE INDEX IF NOT EXISTS documents_session_idx ON documents(session_id);
CREATE INDEX IF NOT EXISTS documents_artifact_idx
  ON documents(workspace_id, relative_path);
CREATE VIRTUAL TABLE IF NOT EXISTS documents_fts USING fts5(
  text,
  content='documents',
  content_rowid='rowid',
  tokenize='porter'
);
CREATE TRIGGER IF NOT EXISTS documents_ai AFTER INSERT ON documents BEGIN
  INSERT INTO documents_fts(rowid, text) VALUES (new.rowid, new.text);
END;
CREATE TRIGGER IF NOT EXISTS documents_ad AFTER DELETE ON documents BEGIN
  INSERT INTO documents_fts(documents_fts, rowid, text)
  VALUES ('delete', old.rowid, old.text);
END;
CREATE TRIGGER IF NOT EXISTS documents_au AFTER UPDATE ON documents BEGIN
  INSERT INTO documents_fts(documents_fts, rowid, text)
  VALUES ('delete', old.rowid, old.text);
  INSERT INTO documents_fts(rowid, text) VALUES (new.rowid, new.text);
END;
|}

let drop_schema_sql =
  {|
DROP TRIGGER IF EXISTS documents_ai;
DROP TRIGGER IF EXISTS documents_ad;
DROP TRIGGER IF EXISTS documents_au;
DROP TABLE IF EXISTS documents_fts;
DROP TABLE IF EXISTS documents;
DROP TABLE IF EXISTS sources;
DROP TABLE IF EXISTS meta;
|}

let get_meta db key =
  query_one db "SELECT value FROM meta WHERE key = ?"
    [Sqlite3.Data.TEXT key]
    (fun stmt -> Sqlite3.column_text stmt 0)

let set_meta db key value =
  query_rows db
    "INSERT INTO meta(key, value) VALUES (?, ?) ON CONFLICT(key) DO UPDATE SET value = excluded.value"
    [Sqlite3.Data.TEXT key; Sqlite3.Data.TEXT value]
    (fun _ -> ())

let ensure_schema db =
  check_fts5 db;
  with_transaction db (fun () ->
      exec db "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)";
      let existing =
        query_one db "SELECT value FROM meta WHERE key = 'schema_version'" []
          (fun stmt -> Sqlite3.column_text stmt 0)
      in
      (match existing with
       | Some version when version = schema_version -> exec db schema_sql
       | Some _ ->
         exec db drop_schema_sql;
         exec db schema_sql;
         set_meta db "schema_version" schema_version
       | None ->
         exec db schema_sql;
         set_meta db "schema_version" schema_version);
      set_meta db "sqlite_version" (sqlite_version ()))

let set_pragmas db busy_ms =
  Sqlite3.busy_timeout db busy_ms;
  let deadline = Unix.gettimeofday () +. (float_of_int busy_ms /. 1000.0) in
  let rec set_wal () =
    let result = ref None in
    let rc =
      try
        Sqlite3.exec_not_null db
          ~cb:(fun row _headers -> result := Some row.(0))
          "PRAGMA journal_mode=WAL"
      with Sqlite3.SqliteError message ->
        if busy_message message then Sqlite3.Rc.BUSY
        else raise (Db_error message)
    in
    match rc with
    | Sqlite3.Rc.OK | Sqlite3.Rc.ROW -> (
      match !result with
      | Some value when String.lowercase_ascii value = "wal" -> ()
      | Some value ->
        raise
          (Db_error
             (Printf.sprintf "SQLite journal mode is %s, expected wal" value))
      | None -> raise (Db_error "SQLite journal mode was not returned"))
    | Sqlite3.Rc.BUSY | Sqlite3.Rc.LOCKED ->
      if Unix.gettimeofday () >= deadline then raise Busy
      else (
        ignore (Sqlite3.sleep 25);
        set_wal ())
    | rc -> raise_rc db rc
  in
  set_wal ();
  exec db "PRAGMA synchronous=NORMAL"

let chmod_if_exists path mode =
  try Unix.chmod path mode with Unix.Unix_error _ -> ()

let chmod_index_files path =
  chmod_if_exists path 0o600;
  chmod_if_exists (path ^ "-wal") 0o600;
  chmod_if_exists (path ^ "-shm") 0o600

let with_rw_db ~busy_ms path f =
  let db =
    try Sqlite3.db_open path with Sqlite3.SqliteError message -> raise (Db_error message)
  in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () ->
      set_pragmas db busy_ms;
      ensure_schema db;
      chmod_index_files path;
      f db)

let with_ro_db ~busy_ms path f =
  let db =
    try Sqlite3.db_open ~mode:`READONLY path
    with Sqlite3.SqliteError message -> raise (Db_error message)
  in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () ->
      Sqlite3.busy_timeout db busy_ms;
      check_fts5 db;
      f db)

let index_dir ~session_dir =
  let* root = Session_source.canonical_directory session_dir in
  let directory = Filename.concat root ".session-index" in
  let* directory =
    try
      Unix.mkdir directory 0o700;
      Ok directory
    with
    | Unix.Unix_error (Unix.EEXIST, _, _) -> (
      try
        let stats = Unix.lstat directory in
        if stats.Unix.st_kind = Unix.S_DIR then Ok directory
        else Error (directory ^ " is not a directory")
      with Unix.Unix_error (error, operation, argument) ->
        Error
          (directory ^ ": "
          ^ Session_source.unix_error operation argument error))
    | Unix.Unix_error (error, operation, argument) ->
      Error
        (directory ^ ": " ^ Session_source.unix_error operation argument error)
  in
  try Ok (Unix.realpath directory) with
  | Unix.Unix_error (error, operation, argument) ->
    Error
      (directory ^ ": " ^ Session_source.unix_error operation argument error)

let db_path ~session_dir =
  let* directory = index_dir ~session_dir in
  Ok (Filename.concat directory "index.sqlite3")

let env_int name ~default ~minimum ~maximum =
  match Sys.getenv_opt name with
  | None | Some "" -> Ok default
  | Some value -> (
    match int_of_string_opt (String.trim value) with
    | Some number when number >= minimum && number <= maximum -> Ok number
    | Some _ ->
      Error
        (Printf.sprintf "%s must be an integer between %d and %d" name minimum
           maximum)
    | None -> Error (Printf.sprintf "%s must be an integer" name))

let candidate_limit () =
  env_int "BOILERPLATE_SESSION_INDEX_CANDIDATES" ~default:50 ~minimum:1
    ~maximum:1000

let recency_weight () =
  let* percent =
    env_int "BOILERPLATE_SESSION_INDEX_RECENCY_WEIGHT_PERCENT" ~default:10
      ~minimum:0 ~maximum:100
  in
  Ok (float_of_int percent /. 100.0)

let half_life_days () =
  let* days =
    env_int "BOILERPLATE_SESSION_INDEX_HALF_LIFE_DAYS" ~default:30 ~minimum:1
      ~maximum:36500
  in
  Ok (float_of_int days)

let busy_timeout_ms () =
  let* seconds =
    env_int "BOILERPLATE_SESSION_INDEX_BUSY_TIMEOUT" ~default:5 ~minimum:1
      ~maximum:3600
  in
  Ok (seconds * 1000)

let is_leap_year year =
  year mod 4 = 0 && (year mod 100 <> 0 || year mod 400 = 0)

let days_in_month year month =
  match month with
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 -> if is_leap_year year then 29 else 28
  | _ -> 0

let days_from_civil year month day =
  let year = if month <= 2 then year - 1 else year in
  let era = (if year >= 0 then year else year - 399) / 400 in
  let year_of_era = year - (era * 400) in
  let month_prime = (month + 9) mod 12 in
  let day_of_year = ((153 * month_prime) + 2) / 5 + day - 1 in
  let day_of_era =
    (year_of_era * 365) + (year_of_era / 4) - (year_of_era / 100) + day_of_year
  in
  (era * 146097) + day_of_era - 719468

let parse_digits text position length =
  if position < 0 || position + length > String.length text then None
  else
    let rec loop index value =
      if index = length then Some value
      else
        let character = text.[position + index] in
        if character >= '0' && character <= '9' then
          loop (index + 1) ((value * 10) + (Char.code character - Char.code '0'))
        else None
    in
    loop 0 0

let parse_utc_timestamp input =
  let text = String.trim input in
  let length = String.length text in
  if length < 10 then Error ("invalid UTC timestamp: " ^ input)
  else if text.[4] <> '-' || text.[7] <> '-' then
    Error ("invalid UTC timestamp: " ^ input)
  else
    match
      parse_digits text 0 4, parse_digits text 5 2, parse_digits text 8 2
    with
    | Some year, Some month, Some day
      when month >= 1 && month <= 12 && day >= 1
           && day <= days_in_month year month ->
      let finish hour minute second fraction offset_seconds =
        let days = days_from_civil year month day in
        let seconds =
          (days * 86400) + (hour * 3600) + (minute * 60) + second
          - offset_seconds
        in
        Ok (float_of_int seconds +. fraction)
      in
      if length = 10 then finish 0 0 0 0.0 0
      else
        let separator = text.[10] in
        if separator <> 'T' && separator <> 't' && separator <> ' ' then
          Error ("invalid UTC timestamp: " ^ input)
        else if length < 16 then Error ("invalid UTC timestamp: " ^ input)
        else if text.[13] <> ':' then Error ("invalid UTC timestamp: " ^ input)
        else
          (match parse_digits text 11 2, parse_digits text 14 2 with
          | Some hour, Some minute when hour <= 23 && minute <= 59 ->
            let position = ref 16 in
            let second =
              if !position < length && text.[!position] = ':' then (
                match parse_digits text (!position + 1) 2 with
                | Some second when second <= 59 ->
                  position := !position + 3;
                  second
                | _ -> -1)
              else 0
            in
            if second < 0 then Error ("invalid UTC timestamp: " ^ input)
            else
              let fraction =
                if !position < length && text.[!position] = '.' then (
                  let start = !position + 1 in
                  let rec find_end index =
                    if index < length then
                      let character = text.[index] in
                      if character >= '0' && character <= '9' then find_end (index + 1)
                      else index
                    else index
                  in
                  let finish_index = find_end start in
                  if finish_index = start then None
                  else (
                    let digits = String.sub text start (finish_index - start) in
                    position := finish_index;
                    Some (float_of_string ("0." ^ digits))))
                else Some 0.0
              in
              (match fraction with
               | None -> Error ("invalid UTC timestamp: " ^ input)
               | Some fraction ->
                 let offset_seconds =
                   if !position = length then Some 0
                   else
                     let character = text.[!position] in
                     if character = 'Z' || character = 'z' then (
                       if !position + 1 = length then Some 0 else None)
                     else if character = '+' || character = '-' then
                       let sign = if character = '+' then 1 else -1 in
                       let start = !position + 1 in
                       let parsed =
                         if start + 5 <= length && text.[start + 2] = ':' then
                           match
                             parse_digits text start 2, parse_digits text (start + 3) 2
                           with
                           | Some hour, Some minute -> Some (hour, minute, start + 5)
                           | _ -> None
                         else if start + 4 <= length then
                           match
                             parse_digits text start 2, parse_digits text (start + 2) 2
                           with
                           | Some hour, Some minute -> Some (hour, minute, start + 4)
                           | _ -> None
                         else None
                       in
                       (match parsed with
                        | Some (hour, minute, next)
                          when hour <= 23 && minute <= 59 && next = length ->
                          Some (sign * ((hour * 3600) + (minute * 60)))
                        | _ -> None)
                     else None
                 in
                 (match offset_seconds with
                  | None -> Error ("invalid UTC timestamp: " ^ input)
                  | Some offset_seconds ->
                    finish hour minute second fraction offset_seconds))
          | _ -> Error ("invalid UTC timestamp: " ^ input))
    | _ -> Error ("invalid UTC timestamp: " ^ input)

let format_utc_timestamp timestamp =
  let microseconds = Int64.of_float (floor ((timestamp *. 1_000_000.0) +. 0.5)) in
  let seconds = Int64.div microseconds 1_000_000L in
  let remainder = Int64.to_int (Int64.rem microseconds 1_000_000L) in
  let time = Unix.gmtime (Int64.to_float seconds) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%06dZ"
    (time.Unix.tm_year + 1900) (time.Unix.tm_mon + 1) time.Unix.tm_mday
    time.Unix.tm_hour time.Unix.tm_min time.Unix.tm_sec remainder

let mtime_text timestamp = format_utc_timestamp timestamp

let recency_boost ~now ~weight ~half_life_days ~ts =
  let timestamp =
    match parse_utc_timestamp ts with
    | Ok timestamp -> timestamp
    | Error _ -> now
  in
  let age_days = max 0.0 ((now -. timestamp) /. 86400.0) in
  weight *. (0.5 ** (age_days /. half_life_days))

let normalize_bm25 bm25s =
  let positive = List.map (fun score -> max 0.0 (-.score)) bm25s in
  let top = List.fold_left max 0.0 positive in
  if top <= 0.0 then List.map (fun _ -> 0.0) positive
  else List.map (fun score -> score /. top) positive

let finite_float value =
  match classify_float value with
  | FP_nan | FP_infinite -> false
  | _ -> true

let normalize_scores scores =
  let scores =
    List.map (fun score -> if finite_float score then score else 0.0) scores
  in
  if List.for_all (fun score -> score >= 0.0 && score <= 1.0) scores then scores
  else
    let minimum = List.fold_left min infinity scores in
    let maximum = List.fold_left max neg_infinity scores in
    if maximum -. minimum <= 0.0 then List.map (fun _ -> 0.0) scores
    else
      List.map
        (fun score -> (score -. minimum) /. (maximum -. minimum))
        scores

let whitespace character =
  match character with
  | ' ' | '\t' | '\n' | '\r' | '\011' | '\012' -> true
  | _ -> false

let normalize_whitespace text =
  let buffer = Buffer.create (String.length text) in
  let previous_space = ref false in
  String.iter
    (fun character ->
      if whitespace character then (
        if not !previous_space then Buffer.add_char buffer ' ';
        previous_space := true)
      else (
        Buffer.add_char buffer character;
        previous_space := false))
    text;
  String.trim (Buffer.contents buffer)

let query_terms query =
  let length = String.length query in
  let rec skip index =
    if index < length && whitespace query.[index] then skip (index + 1)
    else index
  in
  let rec finish index =
    if index < length && not (whitespace query.[index]) then finish (index + 1)
    else index
  in
  let rec loop index acc =
    let start = skip index in
    if start = length then List.rev acc
    else
      let stop = finish start in
      let term = String.lowercase_ascii (String.sub query start (stop - start)) in
      loop stop (term :: acc)
  in
  loop 0 []

let replace_all text needle replacement =
  if needle = "" then text
  else
    let buffer = Buffer.create (String.length text) in
    let rec loop index =
      if index >= String.length text then ()
      else if
        index + String.length needle <= String.length text
        && String.sub text index (String.length needle) = needle
      then (
        Buffer.add_string buffer replacement;
        loop (index + String.length needle))
      else (
        Buffer.add_char buffer text.[index];
        loop (index + 1))
    in
    loop 0;
    Buffer.contents buffer

let fts_match_expr mode terms =
  let quote term =
    let escaped = replace_all term "\"" "\"\"" in
    "\"" ^ escaped ^ "\""
  in
  match mode with
  | "or" -> String.concat " OR " (List.map quote terms)
  | "and" -> String.concat " AND " (List.map quote terms)
  | "phrase" -> quote (String.concat " " terms)
  | _ -> invalid_arg "fts_match_expr: invalid mode"

let literal_score_lower text query =
  let rec loop offset score =
    if offset + String.length query > String.length text then score
    else if String.sub text offset (String.length query) = query then
      loop (offset + String.length query) (score + 1)
    else loop (offset + 1) score
  in
  if query = "" then 0 else loop 0 0

let find_lower text query =
  let rec loop offset =
    if offset + String.length query > String.length text then None
    else if String.sub text offset (String.length query) = query then Some offset
    else loop (offset + 1)
  in
  if query = "" then Some 0 else loop 0

let rec utf8_forward text index =
  if index >= String.length text then String.length text
  else if Char.code text.[index] land 0xc0 = 0x80 then
    utf8_forward text (index + 1)
  else index

let best_anchor text terms =
  let lower = String.lowercase_ascii text in
  let best_term, _ =
    List.fold_left
      (fun (best, best_score) term ->
        let score = literal_score_lower lower term in
        if score > best_score then term, score else best, best_score)
      ("", 0) terms
  in
  match find_lower lower best_term with Some position -> position | None -> 0

let snippet_around text terms =
  let max_snippet_bytes = 240 in
  let text = String.trim text in
  if String.length text <= max_snippet_bytes then text
  else
    let anchor = best_anchor text terms in
    let window = max_snippet_bytes - 6 in
    let length = String.length text in
    let desired = anchor - (window / 2) in
    let start = max 0 (min desired (length - window)) |> utf8_forward text in
    let finish = Session_source.safe_cut text (min length (start + window)) in
    let piece = String.sub text start (finish - start) in
    (if start > 0 then "..." else "") ^ piece
    ^ (if finish < length then "..." else "")

let truncate_bytes text limit =
  if String.length text <= limit then text
  else String.sub text 0 (Session_source.safe_cut text limit)

let snippet_window ~window_bytes text terms =
  let text = String.trim text in
  if String.length text <= window_bytes then text
  else
    let anchor = best_anchor text terms in
    let length = String.length text in
    let desired = anchor - (window_bytes / 2) in
    let start = max 0 (min desired (length - window_bytes)) |> utf8_forward text in
    let finish =
      Session_source.safe_cut text (min length (start + window_bytes))
    in
    let piece = String.sub text start (finish - start) in
    (if start > 0 then "..." else "") ^ piece
    ^ (if finish < length then "..." else "")

let candidate_base_label candidate =
  match candidate.source_type with
  | "entry" ->
    Printf.sprintf "session:%s entry=%s offset=%d"
      (Option.value ~default:"?" candidate.session_id)
      (Option.value ~default:"?" candidate.entry_id)
      (Option.value ~default:0 candidate.entry_index)
  | _ ->
    Printf.sprintf "workspace:%s/%s:%d"
      (Option.value ~default:"?" candidate.workspace_id)
      (Option.value ~default:"?" candidate.relative_path)
      (Option.value ~default:0 candidate.line_number)

let candidate_label candidate =
  candidate_base_label candidate ^ " ts=" ^ candidate.ts

let snippet_for ~text ~terms ~ts ~label =
  let header = truncate_bytes (Printf.sprintf "ts=%s %s" ts label) 200 in
  header ^ "\n" ^ snippet_window ~window_bytes:800 text terms

let rerank_snippet candidate terms =
  snippet_for ~text:candidate.text ~terms ~ts:candidate.ts
    ~label:(candidate_base_label candidate)

let combine_errors existing errors =
  let items =
    (match existing with Some value when value <> "" -> [ value ] | _ -> [])
    @ List.rev errors
  in
  match items with
  | [] -> None
  | items ->
    let text = String.concat "\n" items in
    let text, _ = Session_source.truncate text (16 * 1024) in
    Some text

let discover_sources ~session_dir =
  let* root = Session_source.canonical_directory session_dir in
  let* sessions, session_diagnostics =
    Session_source.session_files root
  in
  let* workspaces, workspace_diagnostics =
    Session_source.workspace_directories root
  in
  let diagnostics = ref (session_diagnostics @ workspace_diagnostics) in
  let bounded = ref false in
  let artifact_sources = ref [] in
  let rec add_workspaces = function
    | [] -> Ok ()
    | (id, workspace) :: rest ->
      if List.length !artifact_sources >= Session_source.max_files then (
        bounded := true;
        Ok ())
      else
        let remaining =
          Session_source.max_files - List.length !artifact_sources
        in
        (match Session_source.collect_artifacts ~workspace ~max_files:remaining with
         | Error error ->
           diagnostics :=
             (Printf.sprintf "workspace %s: %s" id error) :: !diagnostics;
           add_workspaces rest
         | Ok (files, collection_bounded) ->
           if collection_bounded then bounded := true;
           List.iter
             (fun relative ->
               let path = Filename.concat workspace relative in
               try
                 let stats = Unix.stat path in
                 artifact_sources :=
                   { workspace_id = id;
                     relative_path = relative;
                     path;
                     size_bytes = Int64.of_int stats.Unix.st_size;
                     mtime_text = mtime_text stats.Unix.st_mtime;
                     inode =
                       (if stats.Unix.st_ino = 0 then None
                        else Some (Int64.of_int stats.Unix.st_ino));
                     within_bounds = true }
                   :: !artifact_sources
               with Unix.Unix_error (error, operation, argument) ->
                 diagnostics :=
                   (Printf.sprintf "workspace:%s/%s: %s" id relative
                      (Session_source.unix_error operation argument error))
                   :: !diagnostics)
             files;
           add_workspaces rest)
  in
  let* () = add_workspaces workspaces in
  let artifacts = List.rev !artifact_sources in
  let bytes = ref 0L in
  let artifacts =
    List.map
      (fun (artifact : artifact_source) ->
        let within_bounds =
          not
            (artifact.size_bytes > Int64.of_int Session_source.max_file_bytes
            || Int64.add !bytes artifact.size_bytes
               > Int64.of_int Session_source.max_total_bytes)
        in
        if within_bounds then
          bytes := Int64.add !bytes artifact.size_bytes
        else bounded := true;
        { artifact with within_bounds })
      artifacts
  in
  let sessions =
    List.map
      (fun file -> { file; mtime_text = mtime_text file.Session_source.mtime })
      sessions
  in
  Ok
    { root;
      sessions;
      artifacts;
      diagnostics = List.rev !diagnostics;
      bounded = !bounded;
      unicode_diagnostics = ref [] }

let encode_unicode_diagnostics diagnostics =
  Yojson.Basic.to_string
    (`List (List.map (fun diagnostic -> `String diagnostic) diagnostics))

let decode_unicode_diagnostics text =
  try
    match Yojson.Basic.from_string text with
    | `List values ->
      List.map
        (function
          | `String diagnostic -> diagnostic
          | _ -> raise (Db_error "invalid Unicode diagnostic in session index"))
        values
    | _ -> raise (Db_error "invalid Unicode diagnostics in session index")
  with Yojson.Json_error message ->
    raise (Db_error ("invalid Unicode diagnostics in session index: " ^ message))

let load_sources db =
  let rows = ref [] in
  query_rows db
    "SELECT path, kind, size_bytes, mtime, inode, offset_bytes, entry_count, error, unicode_diagnostics FROM sources ORDER BY path"
    []
    (fun stmt ->
      let path = Sqlite3.column_text stmt 0 in
      let kind = Sqlite3.column_text stmt 1 in
      let size_bytes = Sqlite3.column_int64 stmt 2 in
      let mtime = Sqlite3.column_text stmt 3 in
      let inode =
        if Sqlite3.column_is_null stmt 4 then None
        else Some (Sqlite3.column_int64 stmt 4)
      in
      let offset_bytes = Sqlite3.column_int64 stmt 5 in
      let entry_count = Sqlite3.column_int stmt 6 in
      let error =
        if Sqlite3.column_is_null stmt 7 then None
        else Some (Sqlite3.column_text stmt 7)
      in
      let unicode_diagnostics =
        if Sqlite3.column_is_null stmt 8 then []
        else decode_unicode_diagnostics (Sqlite3.column_text stmt 8)
      in
      rows :=
        { path; kind; size_bytes; mtime; inode; offset_bytes; entry_count; error;
          unicode_diagnostics }
        :: !rows);
  List.rev !rows

let source_map sources =
  List.fold_left
    (fun map source -> String_map.add source.path source map)
    String_map.empty sources

let current_sources discovery =
  let session_sources =
    List.map
      (fun (source : session_source) ->
        { path = source.file.path;
          kind = "session";
          size_bytes = source.file.size_bytes;
          mtime = source.mtime_text;
          inode = source.file.inode;
          offset_bytes = 0L;
          entry_count = 0;
          error = None;
          unicode_diagnostics = [] })
      discovery.sessions
  in
  let artifact_sources =
    List.map
      (fun (source : artifact_source) ->
        { path = source.path;
          kind = "artifact";
          size_bytes = source.size_bytes;
          mtime = source.mtime_text;
          inode = source.inode;
          offset_bytes = 0L;
          entry_count = 0;
          error = None;
          unicode_diagnostics = [] })
      discovery.artifacts
  in
  session_sources @ artifact_sources

let manifest_equal discovery stored =
  let current = source_map (current_sources discovery) in
  let stored = source_map stored in
  String_map.cardinal current = String_map.cardinal stored
  &&
  String_map.for_all
    (fun path current_source ->
      match String_map.find_opt path stored with
      | None -> false
      | Some stored_source ->
        stored_source.offset_bytes >= 0L
        && current_source.kind = stored_source.kind
        && current_source.size_bytes = stored_source.size_bytes
        && current_source.mtime = stored_source.mtime
        && current_source.inode = stored_source.inode)
    current

let meta_diagnostics discovery =
  discovery.diagnostics
  @ (if discovery.bounded then [ "search bounds reached; results may be incomplete" ]
     else [])

let read_source_errors db =
  let errors = ref [] in
  query_rows db
    "SELECT error FROM sources WHERE error IS NOT NULL AND error <> '' ORDER BY path"
    []
    (fun stmt -> errors := Sqlite3.column_text stmt 0 :: !errors);
  List.rev !errors

let prepare_statements db =
  {
    insert_doc =
      prepare db
        "INSERT INTO documents (doc_id, source_type, session_id, entry_index, entry_id, kind, role, workspace_id, relative_path, line_number, ts, text) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)";
    delete_session_docs =
      prepare db "DELETE FROM documents WHERE session_id = ?";
    delete_artifact_docs =
      prepare db
        "DELETE FROM documents WHERE workspace_id = ? AND relative_path = ?";
    upsert_source =
      prepare db
        "INSERT OR REPLACE INTO sources (path, kind, size_bytes, mtime, inode, offset_bytes, entry_count, error, unicode_diagnostics) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)";
    delete_source = prepare db "DELETE FROM sources WHERE path = ?";
  }

let finalize_statements statements =
  List.iter
    (fun stmt -> ignore (Sqlite3.finalize stmt))
    [ statements.insert_doc; statements.delete_session_docs;
      statements.delete_artifact_docs; statements.upsert_source;
      statements.delete_source ]

let with_statements db f =
  let statements = prepare_statements db in
  Fun.protect
    ~finally:(fun () -> finalize_statements statements)
    (fun () -> f statements)

let opt_text = function None -> Sqlite3.Data.NULL | Some value -> Sqlite3.Data.TEXT value
let opt_int = function None -> Sqlite3.Data.NULL | Some value -> Sqlite3.Data.INT (Int64.of_int value)
let int64 value = Sqlite3.Data.INT value

let upsert_source db statements source =
  exec_stmt db statements.upsert_source
    [ Sqlite3.Data.TEXT source.path;
      Sqlite3.Data.TEXT source.kind;
      int64 source.size_bytes;
      Sqlite3.Data.TEXT source.mtime;
      (match source.inode with None -> Sqlite3.Data.NULL | Some value -> int64 value);
      int64 source.offset_bytes;
      Sqlite3.Data.INT (Int64.of_int source.entry_count);
      opt_text source.error;
      Sqlite3.Data.TEXT (encode_unicode_diagnostics source.unicode_diagnostics) ]

let delete_session_documents db statements session_id =
  exec_stmt db statements.delete_session_docs [ Sqlite3.Data.TEXT session_id ]

let delete_artifact_documents db statements workspace_id relative_path =
  exec_stmt db statements.delete_artifact_docs
    [ Sqlite3.Data.TEXT workspace_id; Sqlite3.Data.TEXT relative_path ]

let insert_document db statements ~doc_id ~source_type ~session_id ~entry_index
    ~entry_id ~kind ~role ~workspace_id ~relative_path ~line_number ~ts ~text =
  exec_stmt db statements.insert_doc
    [ Sqlite3.Data.TEXT doc_id;
      Sqlite3.Data.TEXT source_type;
      opt_text session_id;
      opt_int entry_index;
      opt_text entry_id;
      opt_text kind;
      opt_text role;
      opt_text workspace_id;
      opt_text relative_path;
      opt_int line_number;
      Sqlite3.Data.TEXT ts;
      Sqlite3.Data.TEXT text ]

let strip_cr text =
  let length = String.length text in
  if length > 0 && text.[length - 1] = '\r' then String.sub text 0 (length - 1)
  else text

let optional_string_field name json =
  match Util.field name json with
  | None | Some `Null -> Ok None
  | Some (`String value) -> Ok (Some value)
  | Some _ -> Error (Printf.sprintf "field %s must be a string or null" name)

let parse_entry_line ~line_number ~offset text =
  try
    let json = Yojson.Basic.from_string (strip_cr text) in
    let json, report = Hidden_unicode.clean_json json in
    match Util.string_field "type" json with
    | None -> Error (Printf.sprintf "JSONL line %d has no entry type" line_number)
    | Some kind ->
      let* id = optional_string_field "id" json in
      let* parent_id = optional_string_field "parentId" json in
      let raw =
        { Jsonl.json = json; raw = text; line = line_number; offset }
      in
      Ok ({ Session.raw = raw; id; parent_id; kind }, report)
  with Yojson.Json_error message -> Error message

let valid_header_line text =
  try
    match Yojson.Basic.from_string (strip_cr text) with
    | `Assoc _ as json -> Util.string_field "type" json = Some "session"
    | _ -> false
  with Yojson.Json_error _ -> false

let iter_complete_lines_from path start_offset f =
  let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let start = Int64.to_int start_offset in
      ignore (Unix.lseek fd start Unix.SEEK_SET);
      let buffer = Bytes.create 65536 in
      let line = Buffer.create 4096 in
      let line_start = ref (Int64.of_int start) in
      let consumed = ref (Int64.of_int start) in
      let read_offset = ref start in
      let finished = ref false in
      while not !finished do
        let count = Unix.read fd buffer 0 (Bytes.length buffer) in
        if count = 0 then finished := true
        else (
          for index = 0 to count - 1 do
            let character = Bytes.get buffer index in
            if character = '\n' then (
              let text = Buffer.contents line in
              Buffer.clear line;
              let next = Int64.of_int (!read_offset + index + 1) in
              f ~offset:!line_start ~text;
              line_start := next;
              consumed := next)
            else Buffer.add_char line character
          done;
          read_offset := !read_offset + count)
      done;
      !consumed)

let skippable_empty_message entry =
  if entry.Session.kind <> "message" then false
  else
    match Util.field "message" (Session.json entry) with
    | Some (`Assoc _ as message) -> (
      match Util.field "content" message with
      | None -> true
      | Some _ -> (
        match Content.answer_text message with
        | Ok text -> text = ""
        | Error _ -> false))
    | Some _ | None -> false

let process_entry_line db statements ~session_id ~index ~line ~offset ~errors
    ~unicode_diagnostics =
  let byte_offset = Int64.to_int offset in
  let entry_diagnostic message =
    Printf.sprintf "session %s entry %d at byte %d: %s"
      session_id index byte_offset message
  in
  let raw_valid_utf8 = Session_source.valid_utf8 line in
  let line, raw_report = Hidden_unicode.clean ~coordinate:"jsonl" line in
  let raw_report =
    Hidden_unicode.offset_report ~coordinate:"jsonl" byte_offset raw_report
  in
  let record_diagnostic report =
    let diagnostic = Hidden_unicode.summary report in
    if diagnostic <> "" then
      unicode_diagnostics :=
        entry_diagnostic (String.trim diagnostic) :: !unicode_diagnostics
  in
  match
    parse_entry_line ~line_number:(index + 1) ~offset:byte_offset line
  with
  | Error error ->
    record_diagnostic raw_report;
    errors := entry_diagnostic error :: !errors
  | Ok (entry, decoded_report) ->
    let report = Hidden_unicode.combine_json raw_report decoded_report in
    let skip_empty = skippable_empty_message entry in
    let rendered =
      if skip_empty then Ok ("", Hidden_unicode.empty)
      else Session_source.render_entry_with_report index entry
    in
    match rendered with
    | Error error ->
      record_diagnostic report;
      errors := entry_diagnostic error :: !errors
    | Ok (text, _) ->
      record_diagnostic report;
      let json = Session.json entry in
      (match Util.string_field "timestamp" json with
       | None ->
         errors := entry_diagnostic "missing timestamp" :: !errors
       | Some timestamp -> (
         match parse_utc_timestamp timestamp with
         | Error error ->
           errors := entry_diagnostic error :: !errors
         | Ok parsed_timestamp ->
           let ts = format_utc_timestamp parsed_timestamp in
           let role =
             if entry.kind = "message" then
               match Util.field "message" json with
               | Some message -> Util.string_field "role" message
               | None -> None
             else None
           in
           let strings_valid =
             raw_valid_utf8 && Session_source.valid_utf8 text
             && Session_source.valid_utf8 entry.kind
             && (match entry.id with
                | None -> true
                | Some value -> Session_source.valid_utf8 value)
             && (match role with
                | None -> true
                | Some value -> Session_source.valid_utf8 value)
           in
           if not strings_valid then
             errors := entry_diagnostic "invalid UTF-8" :: !errors
           else if skip_empty then ()
           else
             insert_document db statements
               ~doc_id:(Printf.sprintf "s:%s:%d" session_id index)
               ~source_type:"entry" ~session_id:(Some session_id)
               ~entry_index:(Some index) ~entry_id:entry.id
               ~kind:(Some entry.kind) ~role ~workspace_id:None
               ~relative_path:None ~line_number:None ~ts ~text))

let header_invalid_error = function
  | Some error ->
    contains_substring error "first JSONL record must be a session header"
  | None -> false

let header_missing_error = function
  | Some error -> contains_substring error "session has no header"
  | None -> false

let artifact_lines text =
  let lines = String.split_on_char '\n' text in
  if String.length text > 0 && text.[String.length text - 1] = '\n' then
    match List.rev lines with
    | _ :: rest -> List.rev rest
    | [] -> []
  else lines

let process_session db statements ~session_dir:_ (source : session_source) stored =
  let file = source.file in
  let header_invalid =
    match stored with
    | Some stored_source -> header_invalid_error stored_source.error
    | None -> false
  in
  let header_missing =
    match stored with
    | Some stored_source -> header_missing_error stored_source.error
    | None -> false
  in
  let full_reindex =
    match stored with
    | None -> true
    | Some stored_source ->
      stored_source.kind <> "session"
      || stored_source.inode <> file.inode
      || stored_source.offset_bytes < 0L
      || header_missing
      || file.size_bytes < stored_source.offset_bytes
      || (file.size_bytes = stored_source.offset_bytes
         && stored_source.mtime <> source.mtime_text)
  in
  let existing_error =
    if full_reindex then None
    else match stored with Some stored_source -> stored_source.error | None -> None
  in
  let errors = ref [] in
  let unicode_diagnostics =
    ref
      (match stored with
       | Some stored_source when not full_reindex ->
         List.rev stored_source.unicode_diagnostics
       | _ -> [])
  in
  let entry_count =
    ref
      (match stored with
       | Some stored_source when not full_reindex -> stored_source.entry_count
       | _ -> 0)
  in
  let read_failed = ref false in
  let offset =
    if full_reindex then (
      delete_session_documents db statements file.id;
      let header_seen = ref false in
      let header_ok = ref false in
      let entry_index = ref 0 in
      let next_offset =
        try
          iter_complete_lines_from file.path 0L (fun ~offset ~text ->
              if String.trim text = "" then ()
              else if not !header_seen then (
                header_seen := true;
                header_ok := valid_header_line text;
                if not !header_ok then
                  errors :=
                    Printf.sprintf
                      "skipped session %s: first JSONL record must be a session header"
                      file.id
                    :: !errors)
              else if !header_ok then (
                let index = !entry_index in
                incr entry_index;
                process_entry_line db statements ~session_id:file.id ~index
                  ~line:text ~offset ~errors ~unicode_diagnostics))
        with
        | Unix.Unix_error (error, operation, argument) ->
          read_failed := true;
          errors :=
            Printf.sprintf "skipped session %s: %s" file.id
              (Session_source.unix_error operation argument error)
            :: !errors;
          0L
        | Sys_error message ->
          read_failed := true;
          errors :=
            Printf.sprintf "skipped session %s: %s" file.id message :: !errors;
          0L
      in
      entry_count := !entry_index;
      if not !header_seen then
        errors :=
          Printf.sprintf "skipped session %s: session has no header" file.id
          :: !errors;
      if !read_failed then -1L else next_offset)
    else
      match stored with
      | None -> assert false
      | Some stored_source ->
        if header_invalid then stored_source.offset_bytes
        else if file.size_bytes = stored_source.offset_bytes then
          stored_source.offset_bytes
        else (
          let entry_index = ref !entry_count in
          try
            let next_offset =
              iter_complete_lines_from file.path stored_source.offset_bytes
                (fun ~offset ~text ->
                  if String.trim text = "" then ()
                  else (
                    let index = !entry_index in
                    incr entry_index;
                    process_entry_line db statements ~session_id:file.id ~index
                      ~line:text ~offset ~errors ~unicode_diagnostics))
            in
            entry_count := !entry_index;
            next_offset
          with
          | Unix.Unix_error (error, operation, argument) ->
            read_failed := true;
            errors :=
              Printf.sprintf "skipped session %s: %s" file.id
                (Session_source.unix_error operation argument error)
              :: !errors;
            -1L
          | Sys_error message ->
            read_failed := true;
            errors :=
              Printf.sprintf "skipped session %s: %s" file.id message
              :: !errors;
            -1L)
  in
  if !read_failed then entry_count := 0;
  let error = combine_errors existing_error !errors in
  let unicode_diagnostics = List.rev !unicode_diagnostics in
  upsert_source db statements
    { path = file.path;
      kind = "session";
      size_bytes = file.size_bytes;
      mtime = source.mtime_text;
      inode = file.inode;
      offset_bytes = offset;
      entry_count = !entry_count;
      error;
      unicode_diagnostics }

let process_artifact db statements (source : artifact_source) stored =
  let unicode_diagnostics = ref [] in
  let label =
    Printf.sprintf "workspace:%s/%s" source.workspace_id source.relative_path
  in
  let bound_error = label ^ ": skipped by search size bound" in
  let stored_bound_skipped =
    match stored with
    | Some stored_source -> (
      match stored_source.error with
      | Some error -> contains_substring error "skipped by search size bound"
      | None -> false)
    | None -> false
  in
  let changed =
    match stored with
    | None -> true
    | Some stored_source ->
      stored_source.kind <> "artifact"
      || stored_source.size_bytes <> source.size_bytes
      || stored_source.mtime <> source.mtime_text
      || stored_source.inode <> source.inode
      || stored_source.offset_bytes < 0L
      || (not source.within_bounds) <> stored_bound_skipped
  in
  if changed then (
    delete_artifact_documents db statements source.workspace_id
      source.relative_path;
    let source_row ?(offset_bytes = 0L) ?(unicode_diagnostics = []) error =
      { path = source.path;
        kind = "artifact";
        size_bytes = source.size_bytes;
        mtime = source.mtime_text;
        inode = source.inode;
        offset_bytes;
        entry_count = 0;
        error;
        unicode_diagnostics }
    in
    if not source.within_bounds then
      upsert_source db statements (source_row (Some bound_error))
    else
      match
        Util.read_text ~max_bytes:Session_source.max_file_bytes source.path
      with
      | Error message ->
        upsert_source db statements
          (source_row ~offset_bytes:(-1L) (Some (label ^ ": " ^ message)))
      | Ok text ->
        let errors = ref [] in
        let raw_lines = artifact_lines text in
        let text, report = Hidden_unicode.clean ~coordinate:"file" text in
        let lines = artifact_lines text in
        let lines = List.map2 (fun raw_line line -> raw_line, line) raw_lines lines in
        let diagnostic = Hidden_unicode.summary report in
        if diagnostic <> "" then
          unicode_diagnostics :=
            Printf.sprintf "%s: %s" label (String.trim diagnostic)
            :: !unicode_diagnostics;
        if Session_source.is_binary text then
          upsert_source db statements
            (source_row
               ~unicode_diagnostics:(List.rev !unicode_diagnostics)
               (Some (label ^ ": skipped binary artifact")))
        else
          List.iteri
            (fun index (raw_line, line) ->
              let line_number = index + 1 in
              if Session_source.valid_utf8 raw_line
                 && Session_source.valid_utf8 line then
                insert_document db statements
                  ~doc_id:
                    (Printf.sprintf "w:%s:%s:%d" source.workspace_id
                       source.relative_path line_number)
                  ~source_type:"artifact" ~session_id:None ~entry_index:None
                  ~entry_id:None ~kind:None ~role:None
                  ~workspace_id:(Some source.workspace_id)
                  ~relative_path:(Some source.relative_path)
                  ~line_number:(Some line_number) ~ts:source.mtime_text
                  ~text:line
              else
                errors :=
                  Printf.sprintf "%s:%d: invalid UTF-8" label line_number
                  :: !errors)
            lines;
          upsert_source db statements
            (source_row
               ~unicode_diagnostics:(List.rev !unicode_diagnostics)
               (combine_errors None !errors)))

let artifact_ids_of_path ~root path =
  let prefix = if root = "/" then "/" else root ^ "/" in
  if
    String.length path > String.length prefix
    && String.sub path 0 (String.length prefix) = prefix
  then
    let relative =
      String.sub path (String.length prefix)
        (String.length path - String.length prefix)
    in
    match String.split_on_char '/' relative with
    | component :: rest when Filename.check_suffix component ".workspace" ->
      let workspace_id = Filename.chop_suffix component ".workspace" in
      Some (workspace_id, String.concat "/" rest)
    | _ -> None
  else None

let reconcile db statements discovery stored_sources =
  let current_paths =
    List.fold_left
      (fun set source -> String_map.add source.path () set)
      String_map.empty
      (current_sources discovery)
  in
  List.iter
    (fun source ->
      if not (String_map.mem source.path current_paths) then (
        (match source.kind with
         | "session" ->
           let id =
             Filename.basename source.path
             |> fun name ->
             if Filename.check_suffix name ".jsonl" then
               Filename.chop_suffix name ".jsonl"
             else name
           in
           delete_session_documents db statements id
         | "artifact" -> (
           match artifact_ids_of_path ~root:discovery.root source.path with
           | Some (workspace_id, relative_path) ->
             delete_artifact_documents db statements workspace_id relative_path
           | None -> ())
         | _ -> ());
        exec_stmt db statements.delete_source [ Sqlite3.Data.TEXT source.path ]))
    stored_sources

let rebuild_meta db =
  set_meta db "built_at" (format_utc_timestamp (Unix.time ()))

let seed_unicode_diagnostics (discovery : discovery) stored =
  let diagnostics =
    List.concat_map (fun source -> source.unicode_diagnostics) stored
  in
  discovery.unicode_diagnostics := List.rev diagnostics

let ingest db ~session_dir discovery ~full_rebuild =
  with_statements db (fun statements ->
      if full_rebuild then (
        exec db "DELETE FROM documents";
        exec db "DELETE FROM sources");
      let stored =
        if full_rebuild then String_map.empty
        else source_map (load_sources db)
      in
      List.iter
        (fun (source : session_source) ->
          let existing = String_map.find_opt source.file.path stored in
          process_session db statements ~session_dir source existing)
        discovery.sessions;
      List.iter
        (fun (source : artifact_source) ->
          let existing = String_map.find_opt source.path stored in
          process_artifact db statements source existing)
        discovery.artifacts;
      if not full_rebuild then
        reconcile db statements discovery
          (List.map snd (String_map.bindings stored)));
  seed_unicode_diagnostics discovery (load_sources db);
  discovery

let refresh_internal ~session_dir ~full_rebuild =
  let* discovery = discover_sources ~session_dir in
  let* busy_ms = busy_timeout_ms () in
  let* path = db_path ~session_dir in
  let outcome status discovery =
    { status;
      diagnostics = meta_diagnostics discovery;
      bounded = discovery.bounded;
      unicode_diagnostics = List.rev !(discovery.unicode_diagnostics) }
  in
  let needs_write =
    if full_rebuild then true
    else if not (Sys.file_exists path) then true
    else
      try
        with_ro_db ~busy_ms path (fun db ->
            match get_meta db "schema_version" with
            | Some version when version = schema_version ->
              let stored = load_sources db in
              seed_unicode_diagnostics discovery stored;
              not (manifest_equal discovery stored)
            | _ -> true)
      with
      | Busy | Db_error _ | Sqlite3.SqliteError _ | Sqlite3.Error _ -> true
  in
  if not needs_write then Ok (outcome Refreshed discovery)
  else
    try
      let status, discovery =
        with_rw_db ~busy_ms path (fun db ->
            let stored = load_sources db in
            seed_unicode_diagnostics discovery stored;
            if (not full_rebuild) && manifest_equal discovery stored then
              Refreshed, discovery
            else
              with_transaction db (fun () ->
                  let discovery =
                    ingest db ~session_dir discovery ~full_rebuild
                  in
                  rebuild_meta db;
                  Refreshed, discovery))
      in
      Ok (outcome status discovery)
    with
    | Busy -> Ok (outcome Busy discovery)
    | Db_error message -> Error message
    | Sqlite3.SqliteError message | Sqlite3.Error message -> Error message

let refresh ~session_dir = refresh_internal ~session_dir ~full_rebuild:false

let rebuild ~session_dir =
  match refresh_internal ~session_dir ~full_rebuild:true with
  | Ok { status = Busy; _ } -> Error "session index database is busy"
  | Ok { status = Refreshed; _ } ->
    let* path = db_path ~session_dir in
    let* busy_ms = busy_timeout_ms () in
    (try
       with_ro_db ~busy_ms path (fun db ->
           let documents =
             query_one db "SELECT count(*) FROM documents" []
               (fun stmt -> Sqlite3.column_int64 stmt 0)
             |> Option.value ~default:0L
           in
           let sources =
             query_one db "SELECT count(*) FROM sources" []
               (fun stmt -> Sqlite3.column_int64 stmt 0)
             |> Option.value ~default:0L
           in
           Ok
             (Printf.sprintf "session index rebuilt: %Ld documents, %Ld sources"
                documents sources))
     with
     | Busy -> Error "session index database is busy"
     | Db_error message -> Error message
     | Sqlite3.SqliteError message | Sqlite3.Error message -> Error message)
  | Error message -> Error message

let required_string name arguments =
  match Util.field name arguments with
  | Some (`String value) -> Ok value
  | _ -> Error (name ^ " must be a string")

let optional_int name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`Int value) -> Ok (Some value)
  | _ -> Error (name ^ " must be an integer")

let optional_timestamp name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`String value) -> (
    match parse_utc_timestamp value with
    | Ok timestamp -> Ok (Some timestamp)
    | Error error -> Error (name ^ ": " ^ error))
  | Some _ -> Error (name ^ " must be a string")

let candidate_of_row ~bm25 stmt =
  let text column =
    if Sqlite3.column_is_null stmt column then None
    else Some (Sqlite3.column_text stmt column)
  in
  let integer column =
    if Sqlite3.column_is_null stmt column then None
    else Some (Sqlite3.column_int stmt column)
  in
  { doc_id = Sqlite3.column_text stmt 0;
    source_type = Sqlite3.column_text stmt 1;
    session_id = text 2;
    entry_index = integer 3;
    entry_id = text 4;
    workspace_id = text 5;
    relative_path = text 6;
    line_number = integer 7;
    ts = Sqlite3.column_text stmt 8;
    text = Sqlite3.column_text stmt 9;
    bm25 }

let candidate_columns =
  "doc_id, source_type, session_id, entry_index, entry_id, workspace_id, relative_path, line_number, ts, text"

let session_filter_sql ~alias session_ids =
  match session_ids with
  | None -> "", []
  | Some ids ->
    let placeholders = String.concat "," (List.map (fun _ -> "?") ids) in
    let bindings = List.map (fun id -> Sqlite3.Data.TEXT id) ids in
    ( Printf.sprintf
        " AND (%s.session_id IN (%s) OR %s.workspace_id IN (%s))"
        alias placeholders alias placeholders,
      bindings @ bindings )

let query_candidates_full db ~match_expr ~since ~until ~session_ids ~limit =
  let session_filter, session_bindings = session_filter_sql ~alias:"d" session_ids in
  let filters =
    (match since with Some _ -> " AND d.ts >= ?" | None -> "")
    ^ (match until with Some _ -> " AND d.ts < ?" | None -> "")
    ^ session_filter
  in
  let sql =
    "SELECT d.doc_id, d.source_type, d.session_id, d.entry_index, d.entry_id, d.workspace_id, d.relative_path, d.line_number, d.ts, d.text, bm25(documents_fts) AS bm25 FROM documents_fts JOIN documents d ON d.rowid = documents_fts.rowid WHERE documents_fts MATCH ?"
    ^ filters
    ^ " ORDER BY bm25(documents_fts) ASC, d.doc_id ASC LIMIT ?"
  in
  let bindings =
    [ Sqlite3.Data.TEXT match_expr ]
    @ (match since with Some value -> [ Sqlite3.Data.TEXT value ] | None -> [])
    @ (match until with Some value -> [ Sqlite3.Data.TEXT value ] | None -> [])
    @ session_bindings
    @ [ Sqlite3.Data.INT (Int64.of_int limit) ]
  in
  let candidates = ref [] in
  query_rows db sql bindings (fun stmt ->
      let bm25 = Sqlite3.column_double stmt 10 in
      candidates := candidate_of_row ~bm25 stmt :: !candidates);
  List.rev !candidates

let query_candidates db ~match_expr ~since ~until ~session_ids ~limit =
  match since, until, session_ids with
  | Some _, _, _ | _, Some _, _ | _, _, Some _ ->
    query_candidates_full db ~match_expr ~since ~until ~session_ids ~limit
  | None, None, None -> (
    let top = ref [] in
    query_rows db
      "SELECT rowid, bm25(documents_fts) AS bm25 FROM documents_fts WHERE documents_fts MATCH ? ORDER BY bm25(documents_fts) ASC, rowid ASC LIMIT ?"
      [ Sqlite3.Data.TEXT match_expr;
        Sqlite3.Data.INT (Int64.of_int (limit + 1)) ]
      (fun stmt ->
        top :=
          (Sqlite3.column_int64 stmt 0, Sqlite3.column_double stmt 1)
          :: !top);
    let rows = List.rev !top in
    let tie_at_cutoff =
      match rows with
      | _ when List.length rows <= limit -> false
      | _ ->
        let cutoff = List.nth rows (limit - 1) |> snd in
        let next = List.nth rows limit |> snd in
        next = cutoff
    in
    if tie_at_cutoff then
      query_candidates_full db ~match_expr ~since:None ~until:None
        ~session_ids:None ~limit
    else
      let rows = Session_source.take limit rows in
      let scores = Hashtbl.create (List.length rows) in
      List.iter (fun (rowid, bm25) -> Hashtbl.add scores rowid bm25) rows;
      let placeholders =
        String.concat "," (List.map (fun _ -> "?") rows)
      in
      let sql =
        "SELECT " ^ candidate_columns
        ^ ", rowid FROM documents WHERE rowid IN (" ^ placeholders ^ ")"
      in
      let bindings =
        List.map (fun (rowid, _) -> Sqlite3.Data.INT rowid) rows
      in
      let candidates = ref [] in
      query_rows db sql bindings (fun stmt ->
          let rowid = Sqlite3.column_int64 stmt 10 in
          let bm25 =
            match Hashtbl.find_opt scores rowid with
            | Some bm25 -> bm25
            | None -> 0.0
          in
          candidates := candidate_of_row ~bm25 stmt :: !candidates);
      List.sort
        (fun left right ->
          let by_score = compare left.bm25 right.bm25 in
          if by_score <> 0 then by_score
          else String.compare left.doc_id right.doc_id)
        (List.rev !candidates))

let count_matches db ~match_expr ~since ~until ~session_ids =
  let sql, bindings =
    match since, until, session_ids with
    | None, None, None ->
      ( "SELECT count(*) FROM documents_fts WHERE documents_fts MATCH ?",
        [ Sqlite3.Data.TEXT match_expr ] )
    | _ ->
      let session_filter, session_bindings =
        session_filter_sql ~alias:"d" session_ids
      in
      let filters =
        (match since with Some _ -> " AND d.ts >= ?" | None -> "")
        ^ (match until with Some _ -> " AND d.ts < ?" | None -> "")
        ^ session_filter
      in
      let sql =
        "SELECT count(*) FROM documents_fts JOIN documents d ON d.rowid = documents_fts.rowid WHERE documents_fts MATCH ?"
        ^ filters
      in
      let bindings =
        [ Sqlite3.Data.TEXT match_expr ]
        @ (match since with Some value -> [ Sqlite3.Data.TEXT value ] | None -> [])
        @ (match until with Some value -> [ Sqlite3.Data.TEXT value ] | None -> [])
        @ session_bindings
      in
      sql, bindings
  in
  query_one db sql bindings (fun stmt -> Sqlite3.column_int64 stmt 0)
  |> Option.value ~default:0L
  |> Int64.to_int

type ranked_candidate = {
  candidate : candidate;
  display_text : string;
  score : float;
}

let sort_ranked candidates =
  List.sort
    (fun left right ->
      let by_score = compare right.score left.score in
      if by_score <> 0 then by_score
      else String.compare left.candidate.doc_id right.candidate.doc_id)
    candidates

let page_slice page limit values =
  let rec drop count values =
    if count = 0 then values
    else match values with [] -> [] | _ :: rest -> drop (count - 1) rest
  in
  Session_source.take limit (drop ((page - 1) * limit) values)

let success ?(stderr = "") ?(truncated = false) stdout =
  Ok { Tool.stdout; stderr; exit_code = 0; truncated }

let search ~session_dir arguments =
  let* query = required_string "query" arguments in
  let* () =
    if String.trim query = "" then Error "query must be non-empty" else Ok ()
  in
  let terms = query_terms query in
  let* () = if terms = [] then Error "query must be non-empty" else Ok () in
  let* mode =
    match Util.field "mode" arguments with
    | None -> Ok "or"
    | Some (`String mode) ->
      if List.mem mode [ "or"; "and"; "phrase" ] then Ok mode
      else Error "invalid mode; expected 'or', 'and', or 'phrase'"
    | Some _ -> Error "mode must be a string"
  in
  let* limit =
    match Util.field "limit" arguments with
    | None -> Ok 5
    | Some (`Int value) when value >= 1 && value <= 20 -> Ok value
    | Some _ -> Error "limit must be an integer between 1 and 20"
  in
  let* page =
    match optional_int "page" arguments with
    | Ok (Some value) when value >= 1 -> Ok value
    | Ok None -> Ok 1
    | Ok (Some _) -> Error "page must be a positive integer"
    | Error error -> Error error
  in
  let* since = optional_timestamp "since" arguments in
  let* until = optional_timestamp "until" arguments in
  let* () =
    match since, until with
    | Some since, Some until when since >= until ->
      Error "since must be before until"
    | _ -> Ok ()
  in
  let* session_ids =
    match Util.field "session_id" arguments with
    | None -> Ok None
    | Some (`String id) when id <> "" -> Ok (Some [ id ])
    | Some (`String _) -> Error "session_id must be non-empty"
    | Some (`List values) ->
      let rec parse = function
        | [] -> Ok []
        | `String id :: rest when id <> "" -> (
          match parse rest with
          | Ok ids -> Ok (id :: ids)
          | Error error -> Error error)
        | `String _ :: _ -> Error "session_id must contain non-empty strings"
        | _ :: _ -> Error "session_id must be a string or an array of strings"
      in
      (match parse values with
       | Error error -> Error error
       | Ok [] -> Error "session_id array must not be empty"
       | Ok ids -> Ok (Some (List.sort_uniq String.compare ids)))
    | Some _ -> Error "session_id must be a string or an array of strings"
  in
  let* candidate_limit = candidate_limit () in
  let* weight = recency_weight () in
  let* half_life = half_life_days () in
  let* busy_ms = busy_timeout_ms () in
  let* refresh_outcome = refresh ~session_dir in
  let refresh_busy = refresh_outcome.status = Busy in
  let* path = db_path ~session_dir in
  let* known_session_ids =
    match session_ids with
    | None -> Ok []
    | Some ids ->
      let* files, _ = Session_source.session_files session_dir in
      let* workspaces, _ = Session_source.workspace_directories session_dir in
      Ok
        (List.filter
           (fun id ->
             List.exists (fun file -> file.Session_source.id = id) files
             || List.exists
                  (fun (workspace_id, _) -> workspace_id = id)
                  workspaces)
           ids)
  in
  if refresh_busy && not (Sys.file_exists path) then
    Error "session index refresh busy; no index is available"
  else
    try
      with_ro_db ~busy_ms path (fun db ->
          let source_errors = read_source_errors db in
          let meta_diagnostics = refresh_outcome.diagnostics in
          let bounded = refresh_outcome.bounded in
          let match_expr = fts_match_expr mode terms in
          let since_text =
            Option.map format_utc_timestamp since
          in
          let until_text =
            Option.map format_utc_timestamp until
          in
          let missing_selector_ids =
            match session_ids with
            | None -> []
            | Some ids ->
              List.filter (fun id -> not (List.mem id known_session_ids)) ids
          in
          let selector_empty =
            match session_ids with
            | Some ids -> ids <> [] && List.length missing_selector_ids = List.length ids
            | None -> false
          in
          let total_matches =
            count_matches db ~match_expr ~since:since_text ~until:until_text
              ~session_ids
          in
          let candidates =
            query_candidates db ~match_expr ~since:since_text
              ~until:until_text ~session_ids ~limit:candidate_limit
          in
          let candidates =
            List.map
              (fun candidate ->
                let text, _ =
                  Hidden_unicode.clean ~coordinate:"indexed-text" candidate.text
                in
                { candidate with text })
              candidates
          in
          let now = Unix.time () in
          let reranker_error = ref None in
          let normalized_scores =
            if candidates = [] then []
            else
              let rerank_inputs =
                List.map (fun candidate -> rerank_snippet candidate terms) candidates
              in
              match Rerank.rank_documents ~query rerank_inputs with
              | Ok (Rerank.Disabled) -> normalize_bm25 (List.map (fun c -> c.bm25) candidates)
              | Ok (Rerank.Ranked scores)
                when List.length scores = List.length candidates ->
                normalize_scores scores
              | Ok (Rerank.Ranked _) ->
                reranker_error :=
                  Some "reranker unavailable; results ordered by BM25 + recency";
                normalize_bm25 (List.map (fun c -> c.bm25) candidates)
              | Error _ ->
                reranker_error :=
                  Some "reranker unavailable; results ordered by BM25 + recency";
                normalize_bm25 (List.map (fun c -> c.bm25) candidates)
          in
          let ranked =
            List.map2
              (fun candidate normalized_score ->
                let boost =
                  recency_boost ~now ~weight ~half_life_days:half_life
                    ~ts:candidate.ts
                in
                { candidate;
                  display_text =
                    snippet_around (normalize_whitespace candidate.text) terms;
                  score = normalized_score +. boost })
              candidates normalized_scores
          in
          let ranked = sort_ranked ranked in
          let candidate_cap = total_matches > List.length candidates in
          let source_diagnostics = meta_diagnostics @ source_errors in
          let busy_diagnostic =
            if refresh_busy then [ "index refresh busy; showing current index" ]
            else []
          in
          let cap_diagnostics =
            if candidate_cap then
              [ "search candidate cap reached; results may be incomplete" ]
            else []
          in
          let selector_diagnostics =
            if missing_selector_ids = [] then []
            else
              [ "session selector matched no sessions: "
                ^ String.concat "," missing_selector_ids ]
          in
          let unicode_diagnostics = refresh_outcome.unicode_diagnostics in
          let diagnostics =
            source_diagnostics @ busy_diagnostic @ cap_diagnostics
            @ selector_diagnostics @ unicode_diagnostics
          in
          let incomplete =
            bounded || refresh_busy || source_diagnostics <> []
            || candidate_cap
          in
          let pages_for count =
            if count = 0 then 0 else (count + limit - 1) / limit
          in
          let total_pages = pages_for total_matches in
          let retained_pages = pages_for (List.length ranked) in
          let page_beyond =
            if total_matches = 0 then page > 1 else page > total_pages
          in
          let page_unavailable =
            total_matches > 0 && not page_beyond && page > retained_pages
          in
          let page_ranked =
            if page_beyond || page_unavailable then []
            else page_slice page limit ranked
          in
          let stdout =
            if selector_empty then
              Printf.sprintf
                "No sessions matched the requested session selector.\nTotal matches: 0\nPage %d\n"
                page
            else if total_matches = 0 && page > 1 then
              let prefix =
                if incomplete then
                  "No matches in searched sources; search was incomplete; see diagnostics.\n"
                else ""
              in
              prefix
              ^ Printf.sprintf
                  "Total matches: 0\nPage %d is beyond the available range; no pages are available.\n"
                  page
            else if total_matches = 0 then
              let wording =
                if incomplete then
                  "No matches in searched sources; search was incomplete; see diagnostics.\n"
                else "No matches found.\n"
              in
              Printf.sprintf "%sTotal matches: 0\nPage %d\n" wording page
            else if page_beyond then
              let available =
                if total_pages = 0 then "no pages are available"
                else Printf.sprintf "available pages: 1..%d" total_pages
              in
              Printf.sprintf
                "Total matches: %d\nPage %d is beyond the available range; %s.\n"
                total_matches page available
            else if page_unavailable then
              Printf.sprintf
                "Total matches: %d\nPage %d is unavailable because the %d-candidate cap was reached; retained available pages: 1..%d.\n"
                total_matches page candidate_limit retained_pages
            else
              Printf.sprintf "Total matches: %d\nPage %d\n" total_matches page
              ^ String.concat ""
                  (List.map
                     (fun ranked_candidate ->
                       Printf.sprintf "%s: %s\n"
                         (candidate_label ranked_candidate.candidate)
                         ranked_candidate.display_text)
                     page_ranked)
          in
          let truncated =
            incomplete || page_beyond || page_unavailable
            || total_matches > List.length page_ranked
          in
          let diagnostics =
            match !reranker_error with
            | None -> diagnostics
            | Some message -> diagnostics @ [ message ]
          in
          success stdout
            ~stderr:(Session_source.diagnostics_text (List.rev diagnostics))
            ~truncated)
    with
    | Busy -> Error "session index database is busy"
    | Db_error message -> Error message
    | Sqlite3.SqliteError message | Sqlite3.Error message -> Error message
