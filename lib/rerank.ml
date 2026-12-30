type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

type rank_result = Disabled | Ranked of float list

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

let endpoint_parts url =
  let unsupported_character character =
    Char.code character < 32 || Char.code character = 127 || character = ' '
  in
  if url = "" || String.exists unsupported_character url then
    Error "rerank endpoint contains unsupported whitespace or control characters"
  else if String.contains url '?' || String.contains url '#' then
    Error "rerank endpoint must not contain a query or fragment"
  else
    match Url.parse_http_url url with
    | None -> Error "rerank endpoint must use http or https"
    | Some parts ->
      let* authority =
        Url.parse_authority ~empty_host_first:true ~uri:parts.Url.uri
        parts.Url.authority
        |> Result.map_error (Url.authority_error_message ~label:"rerank endpoint")
      in
      let port =
        match authority.Url.port with
        | Some port -> port
        | None -> if parts.Url.scheme = "http" then 80 else 443
      in
      Ok (parts.Url.scheme, authority.Url.host, port, parts.Url.path)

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

let endpoint_request_json ~format ~model query documents =
  match format with
  | `Deepinfra ->
    `Assoc
      ["queries", `List [`String query];
       "documents", `List (List.map (fun document -> `String document) documents)]
  | `Cohere ->
    let model_fields =
      match model with
      | Some model -> ["model", `String model]
      | None -> []
    in
    `Assoc
      (model_fields
       @ ["query", `String query;
          "documents", `List (List.map (fun document -> `String document) documents);
          "top_n", `Int (List.length documents)])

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

let scores_in_input_order expected scores =
  let ordered = Array.make expected 0.0 in
  List.iter (fun (index, score) -> ordered.(index) <- score) scores;
  Array.to_list ordered

let sort_results_by_scores results scores =
  let scored =
    List.mapi (fun index (result, score) -> result, score, index)
      (List.combine results scores)
  in
  let sorted =
    List.sort
      (fun (left, left_score, left_index) (right, right_score, right_index) ->
        let score_order = Stdlib.compare right_score left_score in
        if score_order <> 0 then score_order
        else
          let position_order = Stdlib.compare left.position right.position in
          if position_order <> 0 then position_order
          else Stdlib.compare left_index right_index)
      scored
  in
  List.map (fun (result, _, _) -> result) sorted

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

let rank_documents_with_endpoint ~query documents =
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
          (Yojson.Basic.to_string (endpoint_request_json ~format ~model query documents))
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
          let* () = validate_endpoint_scores (List.length documents) scores in
          Ok (scores_in_input_order (List.length documents) scores))

let rank_documents ~query documents =
  match optional_env "BOILERPLATE_RERANK_URL" with
  | None -> Ok Disabled
  | Some _ ->
    if documents = [] then Ok (Ranked [])
    else
      let* scores = rank_documents_with_endpoint ~query documents in
      Ok (Ranked scores)

let rank ~query results =
  let results = dedup results in
  if results = [] then Ok []
  else
    let* ranked =
      rank_documents ~query (List.map document_text results)
    in
    match ranked with
    | Disabled -> Ok results
    | Ranked scores when List.length scores = List.length results ->
      Ok (sort_results_by_scores results scores)
    | Ranked _ -> Error "rerank endpoint returned missing scores"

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
