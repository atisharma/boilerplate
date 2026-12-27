type authority_error =
  | Empty_host_or_userinfo
  | Invalid_port
  | Unterminated_ipv6_host
  | Requires_brackets_around_ipv6_host
  | Trailing_junk_after_ipv6_host

type authority = {
  host : string;
  port : int option;
}

type http_url = {
  scheme : string;
  uri : Uri.t;
  authority : string;
  path : string;
}

let ( let* ) = Result.bind

let starts_with prefix value =
  let length = String.length prefix in
  length <= String.length value && String.sub value 0 length = prefix

(* Uri accepts some malformed authorities by moving their contents into the
   path. Keep the raw authority as well, so callers can enforce their existing
   contract before using the parsed components. *)
let raw_parts ~query_delimiters url =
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
      | '/' -> index
      | '?' | '#' when query_delimiters -> index
      | _ -> authority_end (index + 1)
  in
  let authority_end = authority_end 0 in
  let authority = String.sub remainder 0 authority_end in
  let path =
    String.sub remainder authority_end (String.length remainder - authority_end)
  in
  authority, path

let parse_port ~decimal_only value =
  let rec digits index =
    if index = String.length value then true
    else
      match value.[index] with
      | '0'..'9' -> digits (index + 1)
      | _ -> false
  in
  if decimal_only && not (digits 0) then None
  else
    match int_of_string_opt value with
    | Some port when port > 0 && port <= 65535 -> Some port
    | _ -> None

let authority_port_text url =
  let authority, _ = raw_parts ~query_delimiters:true url in
  if authority = "" then None
  else if authority.[0] = '[' then
    match String.index_opt authority ']' with
    | Some close when close + 1 < String.length authority
                      && authority.[close + 1] = ':' ->
      Some
        (String.sub authority (close + 2)
           (String.length authority - close - 2))
    | _ -> None
  else
    match String.rindex_opt authority ':' with
    | Some index ->
      Some
        (String.sub authority (index + 1)
           (String.length authority - index - 1))
    | None -> None

let make_authority ~uri host port =
  (* Uri lowercases hosts and can interpret non-decimal ports differently.
     Use its value when it agrees with the raw authority, and retain the raw
     value otherwise so existing accepted port forms do not change. *)
  let uri_host = Uri.host uri in
  match uri_host with
  | Some "" -> Error Empty_host_or_userinfo
  | _ ->
    let host =
      match uri_host with
      | Some uri_host
        when String.lowercase_ascii uri_host = String.lowercase_ascii host ->
        uri_host
      | _ -> host
    in
    let port =
      match port, Uri.port uri with
      | Some raw_port, Some uri_port when raw_port = uri_port -> Some uri_port
      | Some raw_port, _ -> Some raw_port
      | None, _ -> None
    in
    Ok { host; port }

(* [empty_host_first] preserves the model-versus-rerank error precedence when an
   authority has both an empty host and an invalid port. *)
let parse_authority ~empty_host_first ~uri authority =
  let validate_host host =
    if host = "" then Error Empty_host_or_userinfo else Ok ()
  in
  let validate_first host =
    if empty_host_first then validate_host host else Ok ()
  in
  let validate_last host =
    if empty_host_first then Ok () else validate_host host
  in
  if authority = "" || String.contains authority '@' || Uri.userinfo uri <> None then
    Error Empty_host_or_userinfo
  else if authority.[0] = '[' then (
    match String.index_opt authority ']' with
    | None -> Error Unterminated_ipv6_host
    | Some close ->
      let host = String.sub authority 1 (close - 1) in
      let rest =
        String.sub authority (close + 1)
          (String.length authority - close - 1)
      in
      let* () = validate_first host in
      if rest = "" then (
        let* () = validate_last host in
        make_authority ~uri host None)
      else if rest.[0] <> ':' then Error Trailing_junk_after_ipv6_host
      else
        let port_text =
          String.sub rest 1 (String.length rest - 1)
        in
        (match parse_port ~decimal_only:false port_text with
         | Some port ->
           let* () = validate_last host in
           make_authority ~uri host (Some port)
         | None -> Error Invalid_port))
  else
    let rec colon_count index total =
      if index = String.length authority then total
      else
        colon_count (index + 1)
          (total + if authority.[index] = ':' then 1 else 0)
    in
    if colon_count 0 0 > 1 then Error Requires_brackets_around_ipv6_host
    else
      match String.index_opt authority ':' with
      | Some index ->
        let host = String.sub authority 0 index in
        let* () = validate_first host in
        let port_text =
          String.sub authority (index + 1)
            (String.length authority - index - 1)
        in
        (match parse_port ~decimal_only:false port_text with
         | Some port ->
           let* () = validate_last host in
           make_authority ~uri host (Some port)
         | None -> Error Invalid_port)
      | None -> make_authority ~uri authority None

let parse_http_url url =
  let scheme =
    if starts_with "http://" url then Some "http"
    else if starts_with "https://" url then Some "https"
    else None
  in
  match scheme with
  | None -> None
  | Some scheme -> (
    try
      let uri = Uri.of_string url in
      if Uri.scheme uri <> Some scheme then None
      else
        let authority, path = raw_parts ~query_delimiters:false url in
        Some { scheme; uri; authority; path }
    with _ -> None)

let authority_error_message ~label = function
  | Empty_host_or_userinfo -> label ^ " has an empty host or userinfo"
  | Invalid_port -> label ^ " has an invalid port"
  | Unterminated_ipv6_host -> label ^ " has an unterminated IPv6 host"
  | Requires_brackets_around_ipv6_host ->
    label ^ " requires brackets around IPv6 hosts"
  | Trailing_junk_after_ipv6_host ->
    label ^ " has trailing junk after the IPv6 host"

let valid_port_form url uri =
  let path = Uri.path uri in
  let path_valid = path = "" || path.[0] = '/' in
  let port_valid =
    match authority_port_text url with
    | None -> true
    | Some text -> (
      match parse_port ~decimal_only:true text with
      | Some _ -> true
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
