let ( let* ) = Result.bind

let max_response_bytes = 1_048_576
let max_output_bytes = 8_000
let max_results = 5
let max_error_bytes = 1_048_576

let replace_all text needle replacement =
  if needle = "" then text
  else
    let buffer = Buffer.create (String.length text) in
    let rec loop index =
      if index >= String.length text then ()
      else if index + String.length needle <= String.length text
              && String.sub text index (String.length needle) = needle then (
        Buffer.add_string buffer replacement;
        loop (index + String.length needle))
      else (
        Buffer.add_char buffer text.[index];
        loop (index + 1))
    in
    loop 0;
    Buffer.contents buffer

let redact_secrets secrets text =
  List.fold_left
    (fun text secret ->
      if secret = "" then text else replace_all text secret "[redacted]")
    text secrets

let status_error ?(secrets=[]) status path =
  let detail =
    match
      Util.read_text ~max_bytes:max_error_bytes
        ~max_message:"search error exceeds 1 MiB" path
    with
    | Ok text -> redact_secrets secrets (String.trim text)
    | Error _ -> ""
  in
  if detail = "" then Printf.sprintf "command failed with status %d" status
  else Printf.sprintf "command failed with status %d: %s" status detail

let remove path = try Sys.remove path with Sys_error _ -> ()

let file_size path =
  try Ok (Unix.stat path).Unix.st_size with Unix.Unix_error (error, _, _) ->
    Error ("cannot stat response: " ^ Unix.error_message error)

let contains_text text fragment =
  let length = String.length fragment in
  if length = 0 then true
  else
    let rec loop index =
      index + length <= String.length text
      && (String.sub text index length = fragment || loop (index + 1))
    in
    loop 0

let starts_with prefix value =
  let length = String.length prefix in
  length <= String.length value && String.sub value 0 length = prefix

let ends_with suffix value =
  let length = String.length suffix in
  let value_length = String.length value in
  length <= value_length && String.sub value (value_length - length) length = suffix

let authority_port_text url =
  let scheme_end =
    match String.index_opt url ':' with
    | Some index -> index + 1
    | None -> 0
  in
  let remainder = String.sub url scheme_end (String.length url - scheme_end) in
  let remainder =
    if starts_with "//" remainder then
      String.sub remainder 2 (String.length remainder - 2)
    else remainder
  in
  let rec authority_end index =
    if index >= String.length remainder then index
    else
      match remainder.[index] with
      | '/' | '?' | '#' -> index
      | _ -> authority_end (index + 1)
  in
  let authority = String.sub remainder 0 (authority_end 0) in
  if authority = "" then None
  else if authority.[0] = '[' then
    match String.index_opt authority ']' with
    | Some close when close + 1 < String.length authority
                      && authority.[close + 1] = ':' ->
      Some (String.sub authority (close + 2) (String.length authority - close - 2))
    | _ -> None
  else
    match String.rindex_opt authority ':' with
    | Some index ->
      Some (String.sub authority (index + 1) (String.length authority - index - 1))
    | None -> None

let valid_port_form url uri =
  let path = Uri.path uri in
  let path_valid = path = "" || path.[0] = '/' in
  let port_valid =
    match authority_port_text url with
    | None -> true
    | Some text ->
      let rec digits index =
        if index = String.length text then true
        else
          match text.[index] with
          | '0'..'9' -> digits (index + 1)
          | _ -> false
      in
      digits 0
      && (match int_of_string_opt text with
          | Some port -> port > 0 && port <= 65535
          | None -> false)
  in
  path_valid && port_valid

let valid_port url =
  try valid_port_form url (Uri.of_string url) with _ -> false

let valid_http_scheme value =
  if String.contains value '\n' || String.contains value '\r'
     || String.contains value '\000' || String.contains value ' ' then
    false
  else
    try
      let uri = Uri.of_string value in
      valid_port_form value uri
      &&
      match Uri.scheme uri, Uri.host uri with
      | Some ("http" | "https"), Some host -> host <> "" && Uri.userinfo uri = None
      | _ -> false
    with _ -> false

let rec safe_cut text index =
  if index <= 0 then 0
  else
    let code = Char.code text.[index] in
    if code land 0xc0 = 0x80 then safe_cut text (index - 1) else index

let truncate text limit =
  if String.length text <= limit then text
  else String.sub text 0 (safe_cut text limit)

let rec trim_trailing_slashes value =
  if ends_with "/" value && String.length value > 1 then
    trim_trailing_slashes (String.sub value 0 (String.length value - 1))
  else value

let endpoint () =
  let* base =
    match Sys.getenv_opt "BOILERPLATE_SEARCH_URL" with
    | Some value when String.trim value <> "" -> Ok value
    | _ -> (
      match Sys.getenv_opt "SEARXNG_URL" with
      | Some value when String.trim value <> "" -> Ok value
      | _ -> Error "BOILERPLATE_SEARCH_URL or SEARXNG_URL must be set")
  in
  let base = trim_trailing_slashes (String.trim base) in
  if base = "" then Error "search endpoint is empty"
  else if not (valid_http_scheme base) then Error "search endpoint must use http or https"
  else if String.contains base '?' || String.contains base '#' then
    Error "search endpoint must not contain a query or fragment"
  else if ends_with "/search" base then Ok base
  else Ok (base ^ "/search")

let validate_curl () =
  let curl =
    match Sys.getenv_opt "CURL" with
    | Some curl -> curl
    | None -> "/usr/bin/curl"
  in
  Util.validate_executable ~label:"CURL" curl

(* Curl config files support these escapes inside double quotes. NUL cannot
   be represented in a curl config value and is rejected by the callers. *)
let escape_curl_config value =
  let buffer = Buffer.create (String.length value) in
  String.iter
    (fun character ->
      match character with
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '"' -> Buffer.add_string buffer "\\\""
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\009' -> Buffer.add_string buffer "\\t"
      | '\011' -> Buffer.add_string buffer "\\v"
      | character -> Buffer.add_char buffer character)
    value;
  Buffer.contents buffer

let curl_header name value =
  "header = \"" ^ escape_curl_config (name ^ ": " ^ value) ^ "\"\n"

let percent_encode value =
  let buffer = Buffer.create (String.length value) in
  String.iter
    (fun character ->
      let code = Char.code character in
      if (code >= Char.code 'a' && code <= Char.code 'z')
         || (code >= Char.code 'A' && code <= Char.code 'Z')
         || (code >= Char.code '0' && code <= Char.code '9')
         || character = '-' || character = '.' || character = '_' || character = '~'
      then Buffer.add_char buffer character
      else Buffer.add_string buffer (Printf.sprintf "%%%02X" code))
    value;
  Buffer.contents buffer

let score_field result =
  match Util.field "score" result with
  | Some (`Float score) -> score
  | Some (`Int score) -> float_of_int score
  | Some (`String score) -> (match float_of_string_opt score with Some score -> score | None -> 0.0)
  | _ -> 0.0

let parse_result position result =
  match result with
  | `Assoc _ -> (
    let* title =
      match Util.string_field "title" result with
      | Some title -> Ok title
      | None -> Error "search result has no title"
    in
    let* url =
      match Util.string_field "url" result with
      | Some url -> Ok url
      | None -> Error "search result has no URL"
    in
    if not (valid_http_scheme url) then Error "search result URL must use http or https"
    else
      let content =
        match Util.field "content" result with
        | Some (`String content) -> content
        | _ -> (
          match Util.string_field "snippet" result with
          | Some snippet -> snippet
          | None -> (
            match Util.string_field "abstract" result with
            | Some abstract -> abstract
            | None -> ""))
      in
      Ok
        { Rerank.title; url; content; score = score_field result; position })
  | _ -> Error "search result must be an object"

let render_result result =
  Printf.sprintf "- %s\n  %s\n  %s"
    (truncate result.Rerank.title 200)
    (truncate result.Rerank.url 500)
    (truncate result.Rerank.content 1000)

let rec take count values =
  if count <= 0 then []
  else
    match values with
    | [] -> []
    | value :: rest -> value :: take (count - 1) rest

let rec parse_results position parsed notes = function
  | [] -> Ok (List.rev parsed, List.rev notes)
  | value :: rest -> (
    match parse_result position value with
    | Error error ->
      let note =
        Printf.sprintf "skipped malformed result at position %d: %s" position error
      in
      parse_results (position + 1) parsed (note :: notes) rest
    | Ok parsed_result ->
      parse_results (position + 1) (parsed_result :: parsed) notes rest)

type search_output = {
  output : Tool.output;
  has_results : bool;
  result_count : int;
  results : Rerank.result list;
  notes : string list;
  search_id : string option;
  winner : string option;
  providers : string list;
}

let bound_results_text text =
  if String.length text > max_output_bytes then
    let marker = "\n[results truncated]" in
    (truncate text (max_output_bytes - String.length marker) ^ marker), true
  else text, false

let render_results_text ~notes results =
  let notes_text =
    if notes = [] then ""
    else "\n\nEngine notes: " ^ String.concat "; " notes
  in
  if results = [] then ("No results" ^ notes_text, false)
  else
    let formatted = List.map render_result results in
    let text =
      if notes = [] then
        "[Untrusted search results]\n" ^ String.concat "\n\n" formatted
      else
        "[Untrusted search results]" ^ notes_text ^ "\n"
        ^ String.concat "\n\n" formatted
    in
    bound_results_text text

let make_search_output ~text ~truncated ~notes results =
  { output = { Tool.stdout = text; stderr = ""; exit_code = 0; truncated };
    has_results = results <> []; result_count = List.length results; results; notes;
    search_id = None; winner = None; providers = [] }

let append_search_id stdout search_id =
  match search_id with
  | None -> (stdout, false)
  | Some id ->
    let suffix = "\n\nSearch ID: " ^ id in
    if String.length stdout + String.length suffix <= max_output_bytes then
      (stdout ^ suffix, false)
    else
      let marker = "\n[results truncated]" in
      let available =
        max 0 (max_output_bytes - String.length marker - String.length suffix)
      in
      (truncate stdout available ^ marker ^ suffix, true)

let search_ids text =
  let prefix = "Search ID: " in
  let prefix_length = String.length prefix in
  List.filter_map
    (fun line ->
      if String.length line > prefix_length
         && String.sub line 0 prefix_length = prefix then
        Some (String.sub line prefix_length (String.length line - prefix_length))
      else None)
    (String.split_on_char '\n' text)

let dedup_ids ids =
  let rec loop seen acc = function
    | [] -> List.rev acc
    | id :: rest ->
      if List.mem id seen then loop seen acc rest
      else loop (id :: seen) (id :: acc) rest
  in
  loop [] [] ids

let strip_search_ids ids text =
  let handles = List.map (fun id -> "Search ID: " ^ id) ids in
  String.split_on_char '\n' text
  |> List.filter (fun line -> not (List.mem line handles))
  |> String.concat "\n"

let search_id_suffix ids =
  String.concat ""
    (List.map (fun id -> "\n\nSearch ID: " ^ id) ids)

let ensure_search_handle ~original stdout =
  let original_ids = dedup_ids (search_ids original) in
  let stdout_ids = search_ids stdout in
  let missing =
    List.filter (fun id -> not (List.mem id stdout_ids)) original_ids
  in
  if original_ids = [] || missing = [] then stdout, false
  else
    let content = strip_search_ids original_ids stdout in
    let suffix = search_id_suffix original_ids in
    if String.length suffix > max_output_bytes then
      invalid_arg "too many search handles for the output budget"
    else if String.length content + String.length suffix <= max_output_bytes then
      content ^ suffix, false
    else
      let marker = "\n[results truncated]" in
      let with_marker = marker ^ suffix in
      let use_marker = String.length with_marker <= max_output_bytes in
      let available =
        max_output_bytes - String.length suffix
        - if use_marker then String.length marker else 0
      in
      let prefix = truncate content (max 0 available) in
      prefix ^ (if use_marker then marker else "") ^ suffix, true

let finish_search ~query search =
  let text = search.output.Tool.stdout in
  let search_id =
    if search.has_results then
      match Search_store.save_search ~query ~text with
      | Ok id -> Some id
      | Error _ -> None
    else None
  in
  let stdout, appended_truncated = append_search_id text search_id in
  let truncated = search.output.Tool.truncated || appended_truncated in
  Ok
    { search with
      output = { search.output with Tool.stdout = stdout; Tool.truncated = truncated };
      search_id }

let normalize_host host =
  let host = String.lowercase_ascii host in
  let rec first index =
    if index < String.length host && host.[index] = '.' then first (index + 1)
    else index
  in
  let rec last index =
    if index > 0 && host.[index - 1] = '.' then last (index - 1) else index
  in
  let first = first 0 in
  let last = last (String.length host) in
  if first >= last then None else Some (String.sub host first (last - first))

let url_hostname url =
  try
    match Uri.host (Uri.of_string url) with
    | Some host -> normalize_host host
    | None -> None
  with _ -> None

let normalize_domain raw =
  let trimmed = String.trim raw in
  let excluded = starts_with "-" trimmed in
  let input =
    if excluded then String.trim (String.sub trimmed 1 (String.length trimmed - 1))
    else trimmed
  in
  if input = "" then None
  else
    let with_scheme = if contains_text input "://" then input else "https://" ^ input in
    match url_hostname with_scheme with
    | None -> None
    | Some host ->
      let rec strip_leading index =
        if index < String.length host && host.[index] = '.' then strip_leading (index + 1)
        else index
      in
      let rec strip_trailing index =
        if index > 0 && host.[index - 1] = '.' then strip_trailing (index - 1) else index
      in
      let first = strip_leading 0 in
      let last = strip_trailing (String.length host) in
      if first >= last then None
      else
        let host = String.sub host first (last - first) in
        let length = String.length host in
        let rec valid_characters index =
          if index = length then true
          else
            match host.[index] with
            | 'a'..'z' | '0'..'9' | '.' | '-' -> valid_characters (index + 1)
            | _ -> false
        in
        let rec last_label_start index =
          if index < 0 then 0
          else if host.[index] = '.' then index + 1
          else last_label_start (index - 1)
        in
        let last_start = last_label_start (length - 1) in
        let rec valid_last_label index =
          if index = length then length - last_start >= 2
          else
            match host.[index] with
            | 'a'..'z' -> valid_last_label (index + 1)
            | _ -> false
        in
        let first_valid =
          match host.[0] with
          | 'a'..'z' | '0'..'9' -> true
          | _ -> false
        in
        if first_valid && String.contains host '.' && valid_characters 0
           && valid_last_label last_start
        then Some (excluded, host)
        else None

let domain_filter_parts raws =
  let includes, excludes =
    List.fold_left
      (fun (includes, excludes) raw ->
        match normalize_domain raw with
        | None -> includes, excludes
        | Some (true, domain) -> includes, domain :: excludes
        | Some (false, domain) -> domain :: includes, excludes)
      ([], []) raws
  in
  List.rev includes, List.rev excludes

let domain_filter_allows domains url =
  match domains with
  | [] -> true
  | raws ->
    let includes, excludes = domain_filter_parts raws in
    if includes = [] && excludes = [] then true
    else
      match url_hostname url with
      | None -> false
      | Some host ->
        let matches domain = host = domain || ends_with ("." ^ domain) host in
        if List.exists matches excludes then false
        else includes = [] || List.exists matches includes

let domain_filter_query ~query domains =
  match domains with
  | None -> query
  | Some raws ->
    let includes, excludes = domain_filter_parts raws in
    let parts =
      match includes with
      | [] -> [query]
      | [domain] -> [query; "site:" ^ domain]
      | domains ->
        [query; String.concat " OR " (List.map (fun domain -> "site:" ^ domain) domains)]
    in
    let parts =
      List.fold_left (fun parts domain -> parts @ ["-site:" ^ domain]) parts excludes
    in
    String.concat " " parts

let format_response ~query ~result_limit ~domain_filter response =
  if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else if String.length response > max_response_bytes then
    Error "search response exceeds 1 MiB"
  else
    let* document =
      try Ok (Yojson.Basic.from_string response) with Yojson.Json_error message -> Error message
    in
    match Util.field "results" document with
    | Some (`List results) ->
      let* parsed, notes = parse_results 0 [] [] results in
      let parsed =
        match domain_filter with
        | None -> parsed
        | Some domains ->
          List.filter
            (fun result -> domain_filter_allows domains result.Rerank.url)
            parsed
      in
      if parsed = [] then
        let text, truncated = render_results_text ~notes:(notes) [] in
        Ok (make_search_output ~text ~truncated ~notes [])
      else
        let* ranked = Rerank.rank ~query parsed in
        let selected = take result_limit ranked in
        let text, truncated = render_results_text ~notes:(notes) selected in
        Ok (make_search_output ~text ~truncated ~notes selected)
    | _ -> Error "search response has no results array"

let valid_recency_filter value = List.mem value ["day"; "week"; "month"; "year"]

let execute_url_with_config_and_query ~config_path ~url ~query ~request_query ~normalize
    ~result_limit ~domain_filter ~recency_filter =
  let query = String.trim query in
  let request_query = String.trim request_query in
  let recency_valid =
    match recency_filter with
    | None -> true
    | Some value -> valid_recency_filter value
  in
  if not recency_valid then Error "recencyFilter must be day, week, month, or year"
  else if query = "" then Error "search query is empty"
  else if String.length query > 2000 then Error "search query exceeds 2000 characters"
  else
    let* curl = validate_curl () in
    let* response_path = Util.temp_file "boilerplate-search" ".json" in
    let* error_path = Util.temp_file "boilerplate-search-error" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove response_path; remove error_path)
      (fun () ->
        let url_arguments =
          match config_path with
          | Some path -> ["--config"; path]
          | None -> [url]
        in
        let recency_arguments =
          match recency_filter with
          | None -> []
          | Some value -> ["--data-urlencode"; "time_range=" ^ value]
        in
        let arguments =
          [curl; "--silent"; "--show-error"; "--fail"; "--location";
           "--proto-redir"; "=http,https"; "--get";
           "--data-urlencode"; "q=" ^ request_query; "--data-urlencode"; "format=json";
           "--max-time"; "30"; "--max-filesize"; string_of_int max_response_bytes;
           "--output"; response_path]
          @ recency_arguments @ url_arguments
        in
        let* status = Process.run ~stderr:error_path arguments in
        if status <> 0 then Error (status_error status error_path)
        else
          let* response_size = file_size response_path in
          if response_size > max_response_bytes then Error "search response exceeds 1 MiB"
          else
            let* response = Util.read_text response_path in
            let* normalized = normalize response in
            let* search = format_response ~query ~result_limit ~domain_filter normalized in
            finish_search ~query search)

let execute_url_with_config ~config_path ~url ~query ~normalize ~result_limit ~domain_filter
    ~recency_filter =
  execute_url_with_config_and_query ~config_path ~url ~query ~request_query:query ~normalize
    ~result_limit ~domain_filter ~recency_filter

let execute_url ~url ~query ~result_limit ~domain_filter ~recency_filter =
  execute_url_with_config ~config_path:None ~url ~query ~normalize:(fun response -> Ok response)
    ~result_limit ~domain_filter ~recency_filter

(* technical-debt: process-local, non-reentrant attempt accumulator;
   upgrade path: pass an explicit attempt list through search execution. *)
let current_attempts = ref []

let elapsed_ms started = int_of_float ((Unix.gettimeofday () -. started) *. 1000.)

let record_attempt ~engine ~outcome ~results ~ms =
  let attempt = { Search_stats.engine; outcome; results; ms } in
  current_attempts := attempt :: !current_attempts;
  Search_stats.record_attempt ~engine ~outcome ~results ~ms

let finish_stats_with_mode ~mode ~winner search =
  Search_stats.record_search ~mode ~ok:search.has_results ~winner
    ~results:search.result_count ~attempts:(List.rev !current_attempts);
  let providers =
    match winner with
    | Some winner -> [winner]
    | None -> []
  in
  Ok { search with winner; providers }

let finish_stats ~winner search =
  finish_stats_with_mode ~mode:"chain" ~winner search

let result_details result =
  `Assoc
    ["title", `String result.Rerank.title; "url", `String result.Rerank.url;
     "snippet", `String result.Rerank.content]

let search_item_details ~query search =
  let providers =
    if search.providers <> [] then search.providers
    else
      match search.winner with
      | Some "all" -> []
      | Some winner -> [winner]
      | None -> []
  in
  let provider =
    match providers with
    | [provider] -> `String provider
    | _ -> `Null
  in
  `Assoc
    ["query", `String query; "answer", `String ""; "error", `Null;
     "provider", provider;
     "providers", `List (List.map (fun provider -> `String provider) providers);
     "results", `List (List.map result_details search.results)]

let search_details_with_fetch ~query ~fetch_id search =
  let response_id =
    match search.search_id with
    | Some id -> `String id
    | None -> `Null
  in
  let fetch_id =
    match fetch_id with
    | Some id -> `String id
    | None -> `Null
  in
  `Assoc
    ["responseId", response_id; "fetchId", fetch_id;
     "queries", `List [search_item_details ~query search]]

let search_details ~query search =
  search_details_with_fetch ~query ~fetch_id:None search

let execute_searxng_url ~url ~query ~result_limit ~domain_filter ~recency_filter =
  let request_query = domain_filter_query ~query domain_filter in
  execute_url_with_config_and_query ~config_path:None ~url ~query ~request_query
    ~normalize:(fun response -> Ok response) ~result_limit ~domain_filter ~recency_filter

let execute_searxng_with_recency ~result_limit ~domain_filter ~recency_filter ~query =
  let started = Unix.gettimeofday () in
  match endpoint () with
  | Error error ->
    record_attempt ~engine:"searxng" ~outcome:"fail" ~results:0
      ~ms:(elapsed_ms started);
    Error error
  | Ok endpoint -> (
    match
      execute_searxng_url ~url:endpoint ~query ~result_limit ~domain_filter
        ~recency_filter
    with
    | Ok search ->
      record_attempt ~engine:"searxng"
        ~outcome:(if search.has_results then "answer" else "empty")
        ~results:search.result_count ~ms:(elapsed_ms started);
      Ok search
    | Error error ->
      record_attempt ~engine:"searxng" ~outcome:"fail" ~results:0
        ~ms:(elapsed_ms started);
      Error error)

let execute_searxng ~result_limit ~domain_filter ~query =
  execute_searxng_with_recency ~result_limit ~domain_filter ~recency_filter:None ~query

let execute_mwmbl ~result_limit ~domain_filter ~query =
  let started = Unix.gettimeofday () in
  match execute_url ~url:"https://mwmbl.org/api/v2/search/" ~query ~result_limit ~domain_filter
    ~recency_filter:None with
  | Ok search ->
    record_attempt ~engine:"mwmbl"
      ~outcome:(if search.has_results then "answer" else "empty")
      ~results:search.result_count ~ms:(elapsed_ms started);
    Ok search
  | Error error ->
    record_attempt ~engine:"mwmbl" ~outcome:"fail" ~results:0 ~ms:(elapsed_ms started);
    Error error

let normalize_mojeek response =
  let* document =
    try Ok (Yojson.Basic.from_string response) with Yojson.Json_error message -> Error message
  in
  match Util.field "response" document with
  | Some (`Assoc response_fields) -> (
    match List.assoc_opt "results" response_fields with
    | Some (`List hits) ->
      let normalized =
        List.filter_map
          (fun hit ->
            match Util.string_field "url" hit with
            | None -> None
            | Some url ->
              let title =
                match Util.string_field "title" hit with
                | Some title -> title
                | None -> url
              in
              let content =
                match Util.string_field "desc" hit with
                | Some description -> description
                | None -> ""
              in
              Some (`Assoc ["title", `String title; "url", `String url; "content", `String content]))
          hits
      in
      Ok (Yojson.Basic.to_string (`Assoc ["results", `List normalized]))
    | _ -> Error "Mojeek response has no results array")
  | _ -> Error "Mojeek response has no response object"

let execute_mojeek ~result_limit ~domain_filter ~query =
  match Sys.getenv_opt "MOJEEK_API_KEY" with
  | None | Some "" -> Ok None
  | Some api_key ->
    let* () =
      if String.contains api_key '\000' then
        Error "MOJEEK_API_KEY contains a NUL byte"
      else Ok ()
    in
    let started = Unix.gettimeofday () in
    let* config_path = Util.temp_file "boilerplate-mojeek-config" ".conf" in
    Fun.protect
      ~finally:(fun () -> remove config_path)
      (fun () ->
        let url =
          "https://www.mojeek.com/search?fmt=json&api_key=" ^ percent_encode api_key
        in
        let* () =
          Util.write_text ~chmod:0o600 config_path
            ("url = \"" ^ escape_curl_config url ^ "\"\n")
        in
        let output =
          execute_url_with_config ~config_path:(Some config_path) ~url:"" ~query
            ~normalize:normalize_mojeek ~result_limit ~domain_filter ~recency_filter:None
        in
        (match output with
         | Ok search ->
           record_attempt ~engine:"mojeek"
             ~outcome:(if search.has_results then "answer" else "empty")
             ~results:search.result_count ~ms:(elapsed_ms started)
         | Error _ ->
           record_attempt ~engine:"mojeek" ~outcome:"fail" ~results:0
             ~ms:(elapsed_ms started));
        match output with
        | Ok value -> Ok (Some value)
        | Error error ->
          Error (redact_secrets [api_key; percent_encode api_key] error))

let parse_command_template value =
  let rec string_arguments = function
    | [] -> Ok []
    | `String argument :: rest when not (String.contains argument '\000') -> (
      match string_arguments rest with
      | Error error -> Error error
      | Ok arguments -> Ok (argument :: arguments))
    | _ -> Error "BOILERPLATE_SEARCH_COMMAND must be an array of strings without NUL bytes"
  in
  try
    match Yojson.Basic.from_string value with
    | `List entries -> (
      match string_arguments entries with
      | Error error -> Error error
      | Ok [] -> Error "BOILERPLATE_SEARCH_COMMAND must not be an empty array"
      | Ok ((executable :: _) as arguments) ->
        if String.trim executable = "" then
          Error "BOILERPLATE_SEARCH_COMMAND executable must not be empty"
        else Ok arguments)
    | _ -> Error "BOILERPLATE_SEARCH_COMMAND must be an array of strings"
  with Yojson.Json_error message ->
    Error ("BOILERPLATE_SEARCH_COMMAND contains invalid JSON: " ^ message)

let command_template () =
  match Sys.getenv_opt "BOILERPLATE_SEARCH_COMMAND" with
  | None | Some "" -> Ok None
  | Some value -> Result.map Option.some (parse_command_template value)

let command_timeout_seconds () =
  match Sys.getenv_opt "BOILERPLATE_SEARCH_COMMAND_TIMEOUT" with
  | None | Some "" -> Ok 30
  | Some _ ->
    Util.timeout_seconds ~env:"BOILERPLATE_SEARCH_COMMAND_TIMEOUT" ~default:30

let substitute_command_argument argument ~query ~limit =
  let buffer = Buffer.create (String.length argument) in
  let length = String.length argument in
  let rec loop index =
    if index >= length then ()
    else
      let remainder = String.sub argument index (length - index) in
      if starts_with "{query}" remainder then (
        Buffer.add_string buffer query;
        loop (index + String.length "{query}"))
      else if starts_with "{limit}" remainder then (
        Buffer.add_string buffer (string_of_int limit);
        loop (index + String.length "{limit}"))
      else (
        Buffer.add_char buffer argument.[index];
        loop (index + 1))
  in
  loop 0;
  Buffer.contents buffer

let command_arguments template ~query ~result_limit =
  match template with
  | [] -> Error "BOILERPLATE_SEARCH_COMMAND must not be an empty array"
  | executable :: arguments ->
    let has_query =
      List.exists (fun argument -> contains_text argument "{query}") arguments
    in
    let arguments =
      List.map
        (substitute_command_argument ~query ~limit:result_limit)
        arguments
    in
    Ok (executable :: (if has_query then arguments else arguments @ [query]))

let normalize_command_response response =
  let* document =
    try Ok (Yojson.Basic.from_string response) with
    | Yojson.Json_error message -> Error ("command returned invalid JSON: " ^ message)
  in
  match document with
  | `List _ -> Ok (Yojson.Basic.to_string (`Assoc ["results", document]))
  | `Assoc _ -> (
    match Util.field "results" document with
    | Some (`List _) -> Ok response
    | _ -> Error "command response must contain a results array")
  | _ -> Error "command response must be a JSON array or an object with a results array"

let execute_command_with_template ~template ~result_limit ~domain_filter ~query =
  let query = String.trim query in
  if query = "" then Error "search query is empty"
  else if String.length query > 2000 then Error "search query exceeds 2000 characters"
  else
    let* timeout = command_timeout_seconds () in
    let* timeout_command =
      Util.validate_executable ~label:"/usr/bin/timeout" "/usr/bin/timeout"
    in
    let* error_path = Util.temp_file "boilerplate-command-error" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove error_path)
      (fun () ->
        let* () = Util.write_text ~chmod:0o600 error_path "" in
        let output = Buffer.create 4096 in
        let overflow = ref false in
        let on_stdout chunk =
          if not !overflow then
            let remaining = max_response_bytes - Buffer.length output in
            if String.length chunk <= remaining then
              Buffer.add_string output chunk
            else (
              if remaining > 0 then Buffer.add_substring output chunk 0 remaining;
              overflow := true)
        in
        let* command_arguments =
          command_arguments template ~query ~result_limit
        in
        let arguments =
          [timeout_command; "--kill-after=5"; string_of_int timeout]
          @ command_arguments
        in
        match
          Process.run ~stdin:"/dev/null" ~stderr:error_path ~on_stdout arguments
        with
        | Error error -> Error ("command could not be run: " ^ error)
        | Ok (124 | 137) ->
          Error (Printf.sprintf "command timed out after %d seconds" timeout)
        | Ok status when status <> 0 -> Error (status_error status error_path)
        | Ok 0 when !overflow -> Error "command response exceeds 1 MiB"
        | Ok 0 -> (
          match normalize_command_response (Buffer.contents output) with
          | Error error -> Error error
          | Ok normalized -> (
            match format_response ~query ~result_limit ~domain_filter normalized with
            | Error error -> Error error
            | Ok search -> finish_search ~query search))
        | Ok status ->
          Error (Printf.sprintf "command returned unexpected status %d" status))

let execute_command ~result_limit ~domain_filter ~query =
  match command_template () with
  | Error error -> Error error
  | Ok None -> Ok None
  | Ok (Some template) ->
    let started = Unix.gettimeofday () in
    let output =
      execute_command_with_template ~template ~result_limit ~domain_filter ~query
    in
    (match output with
     | Ok search ->
       record_attempt ~engine:"command"
         ~outcome:(if search.has_results then "answer" else "empty")
         ~results:search.result_count ~ms:(elapsed_ms started)
     | Error _ ->
       record_attempt ~engine:"command" ~outcome:"fail" ~results:0
         ~ms:(elapsed_ms started));
    match output with
    | Ok value -> Ok (Some value)
    | Error error -> Error error

let normalize_kagi response =
  let* document =
    try Ok (Yojson.Basic.from_string response) with Yojson.Json_error message -> Error message
  in
  match Util.field "data" document with
  | Some (`Assoc data_fields) -> (
    match List.assoc_opt "search" data_fields with
    | Some (`List hits) ->
      let normalized =
        List.filter_map
          (fun hit ->
            match Util.string_field "url" hit with
            | None -> None
            | Some url ->
              let title =
                match Util.string_field "title" hit with
                | Some title -> title
                | None -> url
              in
              let content =
                match Util.string_field "snippet" hit with
                | Some snippet -> snippet
                | None -> ""
              in
              Some (`Assoc ["title", `String title; "url", `String url; "content", `String content]))
          hits
      in
      Ok (Yojson.Basic.to_string (`Assoc ["results", `List normalized]))
    | _ -> Error "Kagi response has no search array")
  | _ -> Error "Kagi response has no data object"

let execute_kagi ~result_limit ~domain_filter ~query =
  match Sys.getenv_opt "KAGI_API_KEY" with
  | None | Some "" -> Ok None
  | Some api_key ->
    let* () =
      if String.contains api_key '\000' then Error "KAGI_API_KEY contains a NUL byte"
      else Ok ()
    in
    let started = Unix.gettimeofday () in
    let* curl = validate_curl () in
    let* request_path = Util.temp_file "boilerplate-kagi-request" ".json" in
    let* header_path = Util.temp_file "boilerplate-kagi-headers" ".conf" in
    let* response_path = Util.temp_file "boilerplate-kagi" ".json" in
    let* error_path = Util.temp_file "boilerplate-kagi-error" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove request_path; remove header_path; remove response_path; remove error_path)
      (fun () ->
        let* () =
          Util.write_text ~chmod:0o600 request_path
            (Yojson.Basic.to_string (`Assoc ["query", `String query]))
        in
        let* () =
          Util.write_text ~chmod:0o600 header_path
            (curl_header "Authorization" ("Bearer " ^ api_key)
             ^ curl_header "Content-Type" "application/json")
        in
        let arguments =
          [curl; "--silent"; "--show-error"; "--fail"; "--location";
           "--proto-redir"; "=http,https"; "--request"; "POST";
           "--config"; header_path; "--data-binary"; "@" ^ request_path;
           "--max-time"; "30"; "--max-filesize"; string_of_int max_response_bytes;
           "--output"; response_path; "https://kagi.com/api/v1/search"]
        in
        let* status = Process.run ~stderr:error_path arguments in
        if status <> 0 then Error (status_error ~secrets:[api_key] status error_path)
        else
          let* response_size = file_size response_path in
          let* () =
            if response_size > max_response_bytes then
              Error "search response exceeds 1 MiB"
            else Ok ()
          in
          let* response = Util.read_text response_path in
          let* normalized = normalize_kagi response in
          let* search = format_response ~query ~result_limit ~domain_filter normalized in
          let output = finish_search ~query search in
          (match output with
           | Ok search ->
             record_attempt ~engine:"kagi"
               ~outcome:(if search.has_results then "answer" else "empty")
               ~results:search.result_count ~ms:(elapsed_ms started)
           | Error _ ->
             record_attempt ~engine:"kagi" ~outcome:"fail" ~results:0
               ~ms:(elapsed_ms started));
          match output with
          | Ok value -> Ok (Some value)
          | Error error -> Error error)

let append_notes ~query search notes =
  if notes = [] then Ok search
  else
    let notes = search.notes @ notes in
    let text, truncated = render_results_text ~notes search.results in
    let output_truncated = search.output.Tool.truncated || truncated in
    let search =
      { search with
        notes;
        output =
          { search.output with Tool.stdout = text; Tool.truncated = output_truncated } }
    in
    finish_search ~query search

let execute_command_or_searxng ~result_limit ~domain_filter ~query notes =
  match execute_command ~result_limit ~domain_filter ~query with
  | Error error -> Error error
  | Ok None -> (
    match execute_searxng ~result_limit ~domain_filter ~query with
    | Ok search ->
      let* search = append_notes ~query search (notes @ ["command: not configured"]) in
      finish_stats
        ~winner:(if search.has_results then Some "searxng" else None) search
    | Error error ->
      Error (String.concat "; " (notes @ ["command: not configured"]) ^ "; " ^ error))
  | Ok (Some search) when search.has_results ->
    let* search = append_notes ~query search notes in
    finish_stats ~winner:(Some "command") search
  | Ok (Some _) -> (
    match execute_searxng ~result_limit ~domain_filter ~query with
    | Ok search ->
      let* search = append_notes ~query search (notes @ ["command: no results"]) in
      finish_stats
        ~winner:(if search.has_results then Some "searxng" else None) search
    | Error error ->
      Error (String.concat "; " (notes @ ["command: no results"]) ^ "; " ^ error))

let execute_kagi_or_command ~result_limit ~domain_filter ~query notes =
  match execute_kagi ~result_limit ~domain_filter ~query with
  | Error error -> Error error
  | Ok None ->
    execute_command_or_searxng ~result_limit ~domain_filter ~query
      (notes @ ["kagi: API key not configured"])
  | Ok (Some search) when search.has_results ->
    let* search = append_notes ~query search notes in
    finish_stats ~winner:(Some "kagi") search
  | Ok (Some _) ->
    execute_command_or_searxng ~result_limit ~domain_filter ~query
      (notes @ ["kagi: no results"])

let dedup_attributed results =
  let rec loop seen = function
    | [] -> []
    | (provider, result) :: rest ->
      if List.mem result.Rerank.url seen then loop seen rest
      else (provider, result) :: loop (result.Rerank.url :: seen) rest
  in
  loop [] results

let execute_all_detailed_with_options ~result_limit ~domain_filter ~query =
  if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else
    (current_attempts := [];
     let key_configured name =
      match Sys.getenv_opt name with
      | Some value -> value <> ""
      | None -> false
    in
    let command_attempts =
      match command_template () with
      | Error error -> [("command", fun () -> Error error)]
      | Ok None -> []
      | Ok (Some _) ->
        [("command", fun () -> execute_command ~result_limit ~domain_filter ~query)]
    in
    let attempts =
      [("mwmbl", fun () ->
         Result.map (fun search -> Some search)
           (execute_mwmbl ~result_limit ~domain_filter ~query))]
      @ (if key_configured "MOJEEK_API_KEY" then
           [("mojeek", fun () -> execute_mojeek ~result_limit ~domain_filter ~query)]
         else [])
      @ (if key_configured "KAGI_API_KEY" then
           [("kagi", fun () -> execute_kagi ~result_limit ~domain_filter ~query)]
         else [])
      @ command_attempts
      @ [("searxng", fun () ->
            Result.map (fun search -> Some search)
              (execute_searxng ~result_limit ~domain_filter ~query))]
    in
    let results = List.map (fun (provider, run) -> provider, run ()) attempts in
    let successes =
      List.filter_map
        (fun (provider, result) ->
          match result with
          | Ok (Some search) -> Some (provider, search)
          | _ -> None)
        results
    in
    let input_truncated =
      List.exists (fun (_, search) -> search.output.Tool.truncated) successes
    in
    let errors =
      List.filter_map
        (fun (provider, result) ->
          match result with
          | Error error -> Some (provider, error)
          | _ -> None)
        results
    in
    if successes = [] then
      let message =
        match errors with
        | [] -> "all search providers failed"
        | errors ->
          String.concat "; "
            (List.map (fun (provider, error) -> provider ^ ": " ^ error) errors)
      in
      Search_stats.record_search ~mode:"provider" ~ok:false ~winner:None ~results:0
        ~attempts:(List.rev !current_attempts);
      Error message
    else
      let attributed =
        List.concat
          (List.map
             (fun (provider, search) ->
               List.map (fun result -> provider, result) search.results)
             successes)
      in
      let limited = take result_limit (dedup_attributed attributed) in
      let results = List.map snd limited in
      let output_sections =
        List.fold_left
          (fun sections (provider, result) ->
            match sections with
            | (current, results) :: rest when current = provider ->
              (current, result :: results) :: rest
            | _ -> (provider, [result]) :: sections)
          [] limited
        |> List.rev
        |> List.map (fun (provider, results) ->
          Printf.sprintf "Provider: %s\n%s" provider
            (String.concat "\n\n"
               (List.map render_result (List.rev results))))
      in
      let error_sections =
        List.map
          (fun (provider, error) -> Printf.sprintf "Provider: %s\nError: %s" provider error)
          errors
      in
      let notes = List.concat (List.map (fun (_, search) -> search.notes) successes) in
      let notes_text =
        if notes = [] then ""
        else "\n\nEngine notes: " ^ String.concat "; " notes
      in
      let stdout =
        String.concat "\n\n" (output_sections @ error_sections) ^ notes_text
      in
      let stdout, stdout_truncated = bound_results_text stdout in
      let stderr =
        String.concat "; "
          (List.map (fun (provider, error) -> provider ^ ": " ^ error) errors)
      in
      let has_results = results <> [] in
      let result_count = List.length results in
      let providers =
        List.sort_uniq String.compare (List.map fst limited)
      in
      let search_id =
        if has_results then
          match Search_store.save_search ~query ~text:stdout with
          | Ok id -> Some id
          | Error _ -> None
        else None
      in
      let stdout, appended_truncated = append_search_id stdout search_id in
      let truncated = input_truncated || stdout_truncated || appended_truncated in
      let winner = if has_results then Some "all" else None in
      let search =
        { output = { Tool.stdout = stdout; stderr; exit_code = 0; truncated };
          has_results; result_count; results; notes; search_id;
          winner; providers }
      in
      Search_stats.record_search ~mode:"provider" ~ok:has_results ~winner
        ~results:result_count ~attempts:(List.rev !current_attempts);
      Ok search)

let execute_detailed_with_options ~result_limit ~domain_filter ~query =
  if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else
    (current_attempts := [];
     let result =
       match execute_mwmbl ~result_limit ~domain_filter ~query with
       | Ok search when search.has_results ->
         finish_stats ~winner:(Some "mwmbl") search
       | Ok _ -> (
         match execute_mojeek ~result_limit ~domain_filter ~query with
         | Error error -> Error error
         | Ok None ->
           execute_kagi_or_command ~result_limit ~domain_filter ~query
             ["mwmbl: no results"; "mojeek: API key not configured"]
         | Ok (Some search) when search.has_results ->
           let* search = append_notes ~query search ["mwmbl: no results"] in
           finish_stats ~winner:(Some "mojeek") search
         | Ok (Some _) ->
           execute_kagi_or_command ~result_limit ~domain_filter ~query
             ["mwmbl: no results"; "mojeek: no results"])
       | Error error -> Error error
     in
     (match result with
      | Ok _ -> ()
      | Error _ ->
        Search_stats.record_search ~mode:"chain" ~ok:false ~winner:None ~results:0
          ~attempts:(List.rev !current_attempts));
     result)

let execute_provider_detailed_with_options ~provider ~result_limit ~domain_filter ~query =
  if provider = "auto" then
    execute_detailed_with_options ~result_limit ~domain_filter ~query
  else if provider = "all" then
    execute_all_detailed_with_options ~result_limit ~domain_filter ~query
  else if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else if not (List.mem provider ["mwmbl"; "mojeek"; "kagi"; "command"; "searxng"; "all"]) then
    Error ("unknown search provider: " ^ provider)
  else
    (current_attempts := [];
     let result =
       match provider with
      | "mwmbl" -> execute_mwmbl ~result_limit ~domain_filter ~query
      | "searxng" -> execute_searxng ~result_limit ~domain_filter ~query
      | "mojeek" -> (
        match execute_mojeek ~result_limit ~domain_filter ~query with
        | Ok (Some value) -> Ok value
        | Ok None -> Error "mojeek: API key not configured"
        | Error error -> Error error)
      | "kagi" -> (
        match execute_kagi ~result_limit ~domain_filter ~query with
        | Ok (Some value) -> Ok value
        | Ok None -> Error "kagi: API key not configured"
        | Error error -> Error error)
      | "command" -> (
        match execute_command ~result_limit ~domain_filter ~query with
        | Ok (Some value) -> Ok value
        | Ok None -> Error "command: not configured"
        | Error error -> Error error)
      | provider -> Error ("unknown search provider: " ^ provider)
    in
    match result with
    | Ok search ->
      finish_stats_with_mode ~mode:"provider"
        ~winner:(if search.has_results then Some provider else None) search
    | Error error ->
      Search_stats.record_search ~mode:"provider" ~ok:false ~winner:None ~results:0
        ~attempts:(List.rev !current_attempts);
      Error error)

let execute_detailed_with_limit ~result_limit ~query =
  execute_detailed_with_options ~result_limit ~domain_filter:None ~query

let execute_provider_detailed_with_limit ~provider ~result_limit ~query =
  execute_provider_detailed_with_options ~provider ~result_limit ~domain_filter:None ~query

let execute_detailed_filtered ~domain_filter ~query =
  execute_detailed_with_options ~result_limit:max_results ~domain_filter ~query

let execute_detailed_filtered_with_limit ~result_limit ~domain_filter ~query =
  execute_detailed_with_options ~result_limit ~domain_filter ~query

let execute_provider_detailed_filtered ~provider ~domain_filter ~query =
  execute_provider_detailed_with_options ~provider ~result_limit:max_results ~domain_filter ~query

let execute_provider_detailed_filtered_with_limit ~provider ~result_limit ~domain_filter ~query =
  execute_provider_detailed_with_options ~provider ~result_limit ~domain_filter ~query

let execute_searxng_detailed_with_recency ~result_limit ~domain_filter ~recency_filter ~query =
  let recency_valid =
    match recency_filter with
    | None -> true
    | Some value -> valid_recency_filter value
  in
  if not recency_valid then Error "recencyFilter must be day, week, month, or year"
  else if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else
    (current_attempts := [];
     match execute_searxng_with_recency ~result_limit ~domain_filter ~recency_filter ~query with
    | Ok search ->
      finish_stats_with_mode ~mode:"provider"
        ~winner:(if search.has_results then Some "searxng" else None) search
    | Error error ->
      Search_stats.record_search ~mode:"provider" ~ok:false ~winner:None ~results:0
        ~attempts:(List.rev !current_attempts);
      Error error)

let execute_searxng_detailed ~domain_filter ~recency_filter ~query =
  execute_searxng_detailed_with_recency ~result_limit:max_results ~domain_filter
    ~recency_filter ~query

let execute_with_limit ~result_limit ~query =
  match execute_detailed_with_limit ~result_limit ~query with
  | Ok search -> Ok search.output
  | Error error -> Error error

let execute_provider_with_limit ~provider ~result_limit ~query =
  match execute_provider_detailed_with_limit ~provider ~result_limit ~query with
  | Ok search -> Ok search.output
  | Error error -> Error error

let execute_detailed ~query = execute_detailed_with_limit ~result_limit:max_results ~query

let execute_provider_detailed ~provider ~query =
  execute_provider_detailed_with_limit ~provider ~result_limit:max_results ~query

let execute_provider ~provider ~query =
  execute_provider_with_limit ~provider ~result_limit:max_results ~query

let execute ~query = execute_with_limit ~result_limit:max_results ~query

let execute_items_with ~label ~empty_error ~run ~items =
  if items = [] then Error empty_error
  else
    let results = List.map (fun item -> item, run item) items in
    let sections =
      List.map
        (fun (item, result) ->
          match result with
          | Ok output -> Printf.sprintf "%s: %s\n%s" label item output.Tool.stdout
          | Error error -> Printf.sprintf "%s: %s\nError: %s" label item error)
        results
    in
    let errors =
      List.filter_map
        (fun (item, result) ->
          match result with
          | Ok _ -> None
          | Error error -> Some (Printf.sprintf "%s: %s" item error))
        results
    in
    let succeeded =
      List.exists
        (fun (_, result) ->
          match result with
          | Ok _ -> true
          | Error _ -> false)
        results
    in
    let input_truncated =
      List.exists
        (fun (_, result) ->
          match result with
          | Ok output -> output.Tool.truncated
          | Error _ -> false)
        results
    in
    let original = String.concat "\n\n" sections in
    let stdout, stdout_truncated = bound_results_text original in
    let stdout, handle_truncated = ensure_search_handle ~original stdout in
    Ok
      { Tool.stdout = stdout;
        stderr = String.concat "; " errors;
        exit_code = if succeeded then 0 else 1;
        truncated = input_truncated || stdout_truncated || handle_truncated }

let execute_queries_with ~search ~queries =
  execute_items_with ~label:"Query" ~empty_error:"at least one query is required"
    ~run:(fun query -> search ~query) ~items:queries

let execute_queries_with_limit ~result_limit ~queries =
  if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else execute_queries_with ~search:(execute_with_limit ~result_limit) ~queries

let execute_queries ~queries =
  execute_queries_with_limit ~result_limit:max_results ~queries

let execute_provider_queries_with_limit ~provider ~result_limit ~queries =
  if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else
    execute_queries_with
      ~search:(execute_provider_with_limit ~provider ~result_limit) ~queries

let execute_provider_queries ~provider ~queries =
  execute_provider_queries_with_limit ~provider ~result_limit:max_results ~queries

let validate_provider_list providers =
  if providers = [] then Error "at least one provider is required"
  else if List.mem "auto" providers || List.mem "all" providers then
    Error "auto and all cannot be combined with provider names"
  else
    match
      List.find_opt
        (fun provider ->
          not (List.mem provider ["mwmbl"; "mojeek"; "kagi"; "command"; "searxng"]))
        providers
    with
    | Some provider -> Error ("unknown search provider: " ^ provider)
    | None -> Ok ()

let execute_providers_with_limit ~providers ~result_limit ~query =
  if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else
    let* () = validate_provider_list providers in
    execute_items_with ~label:"Provider" ~empty_error:"at least one provider is required"
      ~run:(fun provider ->
        execute_provider_with_limit ~provider ~result_limit ~query)
      ~items:providers

let execute_providers ~providers ~query =
  execute_providers_with_limit ~providers ~result_limit:max_results ~query

let execute_providers_queries_with_limit ~providers ~result_limit ~queries =
  if result_limit <= 0 || result_limit > 20 then
    Error "result limit must be between 1 and 20"
  else
    let* () = validate_provider_list providers in
    execute_queries_with
      ~search:(fun ~query ->
        execute_providers_with_limit ~providers ~result_limit ~query)
      ~queries

let execute_providers_queries ~providers ~queries =
  execute_providers_queries_with_limit ~providers ~result_limit:max_results ~queries
