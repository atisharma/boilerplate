type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

let dedup results =
  let rec loop seen acc = function
    | [] -> List.rev acc
    | result :: rest when List.mem result.url seen -> loop seen acc rest
    | result :: rest -> loop (result.url :: seen) (result :: acc) rest
  in
  loop [] [] results

let ( let* ) = Result.bind

let remove path = try Sys.remove path with Sys_error _ -> ()

let finite_float value =
  match classify_float value with
  | FP_nan | FP_infinite -> false
  | _ -> true

let rec map_result f = function
  | [] -> Ok []
  | value :: rest -> (
    match f value with
    | Error error -> Error error
    | Ok mapped -> (
      match map_result f rest with
      | Error error -> Error error
      | Ok mapped_rest -> Ok (mapped :: mapped_rest)))

let max_endpoint_response_bytes = 1_048_576

let optional_env name =
  match Sys.getenv_opt name with
  | Some value when value <> "" -> Some value
  | _ -> None

let starts_with prefix value =
  let length = String.length prefix in
  length <= String.length value && String.sub value 0 length = prefix

let validate_model = function
  | None -> Ok None
  | Some model when String.contains model '\000' ->
    Error "BOILERPLATE_RERANK_MODEL contains a NUL byte"
  | Some model when String.trim model = "" ->
    Error "BOILERPLATE_RERANK_MODEL must not be empty or whitespace-only"
  | Some model
    when String.exists (fun character -> Char.code character < 32 || Char.code character = 127) model ->
    Error "BOILERPLATE_RERANK_MODEL contains control characters"
  | Some model -> Ok (Some model)

let api_key_configuration () =
  match optional_env "BOILERPLATE_RERANK_API_KEY" with
  | Some key when String.contains key '\000' ->
    Error "BOILERPLATE_RERANK_API_KEY contains a NUL byte"
  | key -> Ok key

let timeout_configuration () =
  match Sys.getenv_opt "BOILERPLATE_RERANK_TIMEOUT" with
  | None | Some "" -> Ok 30
  | Some _ -> Util.timeout_seconds ~env:"BOILERPLATE_RERANK_TIMEOUT" ~default:30

let parse_port value =
  match int_of_string_opt value with
  | Some port when port > 0 && port <= 65535 -> Some port
  | _ -> None

let authority_parts authority =
  if authority = "" || String.contains authority '@' then
    Error "rerank endpoint has an empty host or userinfo"
  else if authority.[0] = '[' then (
    match String.index_opt authority ']' with
    | Some close ->
      let host = String.sub authority 1 (close - 1) in
      let rest =
        String.sub authority (close + 1) (String.length authority - close - 1)
      in
      if host = "" then Error "rerank endpoint has an empty host or userinfo"
      else if rest = "" then Ok (host, None)
      else if rest.[0] <> ':' then
        Error "rerank endpoint has trailing junk after the IPv6 host"
      else
        (match parse_port (String.sub rest 1 (String.length rest - 1)) with
         | Some port -> Ok (host, Some port)
         | None -> Error "rerank endpoint has an invalid port")
    | None -> Error "rerank endpoint has an unterminated IPv6 host")
  else
    let rec colon_count index total =
      if index = String.length authority then total
      else
        colon_count (index + 1)
          (total + if authority.[index] = ':' then 1 else 0)
    in
    if colon_count 0 0 > 1 then
      Error "rerank endpoint requires brackets around IPv6 hosts"
    else
      match String.index_opt authority ':' with
      | Some index ->
        let host = String.sub authority 0 index in
        let port_text =
          String.sub authority (index + 1) (String.length authority - index - 1)
        in
        if host = "" then Error "rerank endpoint has an empty host or userinfo"
        else
          (match parse_port port_text with
           | Some port -> Ok (host, Some port)
           | None -> Error "rerank endpoint has an invalid port")
      | None -> Ok (authority, None)

let endpoint_parts url =
  let unsupported_character character =
    Char.code character < 32 || Char.code character = 127 || character = ' '
  in
  if url = "" || String.exists unsupported_character url then
    Error "rerank endpoint contains unsupported whitespace or control characters"
  else if String.contains url '?' || String.contains url '#' then
    Error "rerank endpoint must not contain a query or fragment"
  else
    let scheme =
      if starts_with "http://" url then Some (7, "http")
      else if starts_with "https://" url then Some (8, "https")
      else None
    in
    match scheme with
    | None -> Error "rerank endpoint must use http or https"
    | Some (scheme_length, scheme) ->
      let remainder =
        String.sub url scheme_length (String.length url - scheme_length)
      in
      let authority_end =
        match String.index_opt remainder '/' with
        | Some index -> index
        | None -> String.length remainder
      in
      let authority = String.sub remainder 0 authority_end in
      let path =
        String.sub remainder authority_end
          (String.length remainder - authority_end)
      in
      let* host, port = authority_parts authority in
      let port = match port with Some port -> port | None -> if scheme = "http" then 80 else 443 in
      Ok (scheme, host, port, path)

let resolve_endpoint url =
  let* scheme, host, port, path = endpoint_parts url in
  let* addresses = Net.resolve_ipv4_addresses ~kind:"rerank endpoint" host in
  if scheme = "https" then
    if
      List.for_all
        (fun address ->
          Net.is_public_ipv4 address || Net.is_loopback_or_rfc1918 address)
        addresses
    then Ok (scheme, host, port, path, addresses)
    else Error "rerank endpoint resolved to an unsupported address"
  else if List.for_all Net.is_loopback_or_rfc1918 addresses then
    Ok (scheme, host, port, path, addresses)
  else
    Error
      "rerank endpoint must resolve only to loopback or private addresses for http, or use https for public addresses"

let ends_with suffix value =
  let suffix_length = String.length suffix in
  String.length value >= suffix_length
  && String.sub value (String.length value - suffix_length) suffix_length = suffix

let normalize_host host =
  let lowered = String.lowercase_ascii host in
  let length = String.length lowered in
  if length > 0 && lowered.[length - 1] = '.' then
    String.sub lowered 0 (length - 1)
  else lowered

let endpoint_format ~host ~path =
  match optional_env "BOILERPLATE_RERANK_FORMAT" with
  | Some "cohere" -> Ok `Cohere
  | Some "deepinfra" -> Ok `Deepinfra
  | None | Some "" | Some "auto" ->
    let host = normalize_host host in
    let deepinfra_host =
      host = "deepinfra.com" || ends_with ".deepinfra.com" host
    in
    if deepinfra_host || starts_with "/v1/inference/" path then Ok `Deepinfra
    else Ok `Cohere
  | Some _ -> Error "rerank format must be auto, cohere, or deepinfra"

let file_size path =
  try Ok (Unix.stat path).Unix.st_size with Unix.Unix_error (error, _, _) ->
    Error ("cannot stat rerank response: " ^ Unix.error_message error)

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

let endpoint_status_error api_key status path =
  let detail =
    match Util.read_text ~max_bytes:max_endpoint_response_bytes
            ~max_message:"rerank endpoint error exceeds 1 MiB" path with
    | Ok text -> String.trim text
    | Error _ -> ""
  in
  let detail =
    match api_key with
    | Some key when key <> "" -> replace_all detail key "[redacted]"
    | _ -> detail
  in
  let message =
    if status = 28 then "rerank endpoint request timed out"
    else if status = 22 then "rerank endpoint HTTP request failed"
    else "rerank endpoint request failed"
  in
  let message = Printf.sprintf "%s (curl status %d)" message status in
  if detail = "" then message else message ^ ": " ^ detail

let document_text result = result.title ^ "\n" ^ result.content

let endpoint_request_json ~format ~model query results =
  match format with
  | `Deepinfra ->
    `Assoc
      ["queries", `List [`String query];
       "documents", `List (List.map (fun result -> `String (document_text result)) results)]
  | `Cohere ->
    let model_fields =
      match model with
      | Some model -> ["model", `String model]
      | None -> []
    in
    `Assoc
      (model_fields
       @ ["query", `String query;
          "documents", `List (List.map (fun result -> `String (document_text result)) results);
          "top_n", `Int (List.length results)])

let escape_curl_config value =
  let buffer = Buffer.create (String.length value) in
  String.iter
    (fun character ->
      match character with
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '"' -> Buffer.add_string buffer "\\\""
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | character -> Buffer.add_char buffer character)
    value;
  Buffer.contents buffer

let curl_header name value =
  "header = \"" ^ escape_curl_config (name ^ ": " ^ value) ^ "\"\n"

let endpoint_score fields =
  let value =
    match List.assoc_opt "relevance_score" fields with
    | Some value -> Some value
    | None -> List.assoc_opt "score" fields
  in
  match value with
  | Some (`Float score) when finite_float score -> Ok score
  | Some (`Int score) ->
    let score = float_of_int score in
    if finite_float score then Ok score
    else Error "rerank endpoint returned an invalid relevance score"
  | _ -> Error "rerank endpoint returned an invalid relevance score"

let parse_endpoint_score_entry entry =
  match entry with
  | `Assoc fields -> (
    match List.assoc_opt "index" fields with
    | Some (`Int index) ->
      let* score = endpoint_score fields in
      Ok (index, score)
    | _ -> Error "rerank endpoint returned an invalid document index")
  | _ -> Error "rerank endpoint score entry must be an object"

let parse_deepinfra_score index entry =
  match entry with
  | `Float score when finite_float score -> Ok (index, score)
  | `Int score ->
    let score = float_of_int score in
    if finite_float score then Ok (index, score)
    else Error "rerank endpoint returned an invalid relevance score"
  | _ -> Error "rerank endpoint returned an invalid relevance score"

let parse_endpoint_scores ~format response =
  let* document =
    try Ok (Yojson.Basic.from_string response) with Yojson.Json_error _ ->
      Error "rerank endpoint returned malformed JSON"
  in
  match format with
  | `Deepinfra -> (
    match Util.field "scores" document with
    | Some (`List entries) ->
      let rec loop index acc = function
        | [] -> Ok (List.rev acc)
        | entry :: rest ->
          let* score = parse_deepinfra_score index entry in
          loop (index + 1) (score :: acc) rest
      in
      loop 0 [] entries
    | _ -> Error "rerank endpoint response has no scores array")
  | `Cohere ->
    let entries =
      match Util.field "results" document with
      | Some (`List entries) -> Ok entries
      | Some _ -> Error "rerank endpoint results field must be an array"
      | None -> (
        match Util.field "data" document with
        | Some (`List entries) -> Ok entries
        | Some _ -> Error "rerank endpoint data field must be an array"
        | None -> Error "rerank endpoint response has no results or data array")
    in
    let* entries = entries in
    map_result parse_endpoint_score_entry entries

let validate_endpoint_scores expected scores =
  let rec loop seen = function
    | [] ->
      if List.length seen = expected then Ok ()
      else Error "rerank endpoint returned missing scores"
    | (index, _) :: rest ->
      if index < 0 || index >= expected then
        Error "rerank endpoint returned an out-of-range document index"
      else if List.mem index seen then
        Error "rerank endpoint returned a duplicate document index"
      else loop (index :: seen) rest
  in
  loop [] scores

let sort_endpoint_results results scores =
  let scored =
    List.map
      (fun (index, score) ->
        let result = List.nth results index in
        result, score, index)
      scores
  in
  let sorted =
    List.sort
      (fun (left, left_score, left_index) (right, right_score, right_index) ->
        let score_order = Stdlib.compare right_score left_score in
        if score_order <> 0 then score_order
        else
          let position_order =
            Stdlib.compare left.position right.position
          in
          if position_order <> 0 then position_order
          else Stdlib.compare left_index right_index)
      scored
  in
  Ok (List.map (fun (result, _, _) -> result) sorted)

let bracket_ipv6 value =
  if String.contains value ':' then "[" ^ value ^ "]" else value

let resolve_arguments host port addresses =
  List.flatten
    (List.map
       (fun address ->
         [ "--resolve";
           Printf.sprintf "%s:%d:%s" (bracket_ipv6 host) port
             (bracket_ipv6 address) ])
       addresses)

let rank_with_endpoint ~query results =
  let results = dedup results in
  let* url =
    match optional_env "BOILERPLATE_RERANK_URL" with
    | Some url -> Ok url
    | None -> Error "BOILERPLATE_RERANK_URL must be set"
  in
  let* _scheme, host, port, path, addresses = resolve_endpoint url in
  let* format = endpoint_format ~host ~path in
  let* timeout = timeout_configuration () in
  let* api_key = api_key_configuration () in
  let* model = validate_model (optional_env "BOILERPLATE_RERANK_MODEL") in
  let curl =
    match Sys.getenv_opt "CURL" with
    | Some curl when curl <> "" -> curl
    | _ -> "/usr/bin/curl"
  in
  let* curl = Util.validate_executable ~label:"CURL" curl in
  let paths = ref [] in
  Fun.protect
    ~finally:(fun () -> List.iter remove !paths)
    (fun () ->
      let temp prefix suffix =
        let* path = Util.temp_file prefix suffix in
        paths := path :: !paths;
        Ok path
      in
      let* request_path = temp "boilerplate-rerank-endpoint-request" ".json" in
      let* config_path = temp "boilerplate-rerank-endpoint-config" ".conf" in
      let* response_path = temp "boilerplate-rerank-endpoint-response" ".json" in
      let* error_path = temp "boilerplate-rerank-endpoint-error" ".txt" in
      let* () =
        Util.write_text ~chmod:0o600 request_path
          (Yojson.Basic.to_string (endpoint_request_json ~format ~model query results))
      in
      let authorization =
        match api_key with
        | Some key -> curl_header "Authorization" ("Bearer " ^ key)
        | None -> ""
      in
      let* () =
        Util.write_text ~chmod:0o600 config_path
          (curl_header "Content-Type" "application/json" ^ authorization)
      in
      let arguments =
        [curl; "--silent"; "--show-error"; "--fail"; "--ipv4";
         "--request"; "POST";
         "--connect-timeout"; string_of_int timeout;
         "--max-time"; string_of_int timeout;
         "--max-filesize"; string_of_int max_endpoint_response_bytes;
         "--config"; config_path;
         "--data-binary"; "@" ^ request_path;
         "--output"; response_path]
        @ resolve_arguments host port addresses @ [url]
      in
      let* status = Process.run ~stderr:error_path arguments in
      if status <> 0 then Error (endpoint_status_error api_key status error_path)
      else
        let* response_size = file_size response_path in
        if response_size > max_endpoint_response_bytes then
          Error "rerank endpoint response exceeds 1 MiB"
        else
          let* response =
            Util.read_text ~max_bytes:max_endpoint_response_bytes
              ~max_message:"rerank endpoint response exceeds 1 MiB" response_path
          in
          let* scores = parse_endpoint_scores ~format response in
          let* () = validate_endpoint_scores (List.length results) scores in
          sort_endpoint_results results scores)

let rank ~query results =
  if results = [] then Ok []
  else
    match optional_env "BOILERPLATE_RERANK_URL" with
    | Some _ -> rank_with_endpoint ~query results
    | None -> Ok (dedup results)

let format_label = function
  | `Cohere -> "cohere"
  | `Deepinfra -> "deepinfra"

let status_json () =
  let api_key = optional_env "BOILERPLATE_RERANK_API_KEY" in
  let model = optional_env "BOILERPLATE_RERANK_MODEL" in
  let endpoint = optional_env "BOILERPLATE_RERANK_URL" in
  let configured_format =
    match Sys.getenv_opt "BOILERPLATE_RERANK_FORMAT" with
    | Some value when value <> "" -> value
    | _ -> "auto"
  in
  let timeout = timeout_configuration () in
  let redact text =
    match api_key with
    | Some key when key <> "" -> replace_all text key "[redacted]"
    | _ -> text
  in
  let make ~enabled ~validity ~effective ~error endpoint =
    let endpoint_fields =
      match endpoint with
      | Some value when validity = "valid" -> ["endpoint", `String (redact value)]
      | Some _ | None -> []
    in
    let model_json =
      match model with
      | Some value -> `String (redact value)
      | None -> `Null
    in
    let timeout_json =
      match timeout with
      | Ok seconds -> `Int seconds
      | Error _ -> `Null
    in
    let error_json =
      match error with
      | Some message -> `String (redact message)
      | None -> `Null
    in
    `Assoc
      (endpoint_fields
       @ ["enabled", `Bool enabled; "endpointModel", model_json;
          "configuredFormat", `String (redact configured_format);
          "effectiveFormat",
          (match effective with
           | Some value -> `String value
           | None -> `Null);
          "timeoutSeconds", timeout_json;
          "apiKeyConfigured", `Bool (api_key <> None);
          "validity", `String validity; "error", error_json])
  in
  match endpoint with
  | None ->
    let validated =
      let* timeout_seconds = timeout in
      let* _model = validate_model model in
      let* _api_key = api_key_configuration () in
      Ok timeout_seconds
    in
    let error =
      match validated with
      | Ok _ -> None
      | Error error -> Some error
    in
    make ~enabled:false ~validity:"disabled" ~effective:None ~error:(error) None
  | Some url -> (
    let validated =
      let* _scheme, host, _port, path, _addresses = resolve_endpoint url in
      let* format = endpoint_format ~host ~path in
      let* timeout_seconds = timeout in
      let* _model = validate_model model in
      let* _api_key = api_key_configuration () in
      Ok (format, timeout_seconds)
    in
    match validated with
    | Error error ->
      make ~enabled:true ~validity:"invalid" ~effective:None
        ~error:(Some error) None
    | Ok (format, _timeout_seconds) ->
      make ~enabled:true ~validity:"valid"
        ~effective:(Some (format_label format)) ~error:None (Some url))
