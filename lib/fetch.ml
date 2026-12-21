let ( let* ) = Result.bind

let read_text path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let length = in_channel_length channel in
        if length > 5_242_880 then Error "fetched content exceeds 5 MiB"
        else Ok (really_input_string channel length))
  with Sys_error message -> Error message | End_of_file -> Error "unexpected end of file"

let remove path = try Sys.remove path with Sys_error _ -> ()

let file_size path =
  try Ok (Unix.stat path).Unix.st_size with Unix.Unix_error (error, _, _) ->
    Error ("cannot stat fetched content: " ^ Unix.error_message error)

let status_error status path =
  let detail =
    match read_text path with
    | Ok text -> String.trim text
    | Error _ -> ""
  in
  if detail = "" then Printf.sprintf "command failed with status %d" status
  else Printf.sprintf "command failed with status %d: %s" status detail

let url_parts url =
  try
    let uri = Uri.of_string url in
    let scheme = Uri.scheme uri in
    if scheme <> Some "http" && scheme <> Some "https" then
      Error "fetch URL must use http or https"
    else
      match Uri.host uri with
      | None | Some "" -> Error "fetch URL has an empty host or userinfo"
      | Some host ->
        if Uri.userinfo uri <> None then Error "fetch URL has an empty host or userinfo"
        else if String.contains host ':' then Error "IPv6 fetch URLs are not supported"
        else if not (Web.valid_port url) then Error "fetch URL has an invalid port"
        else
          let port =
            match Uri.port uri with
            | Some port -> port
            | None -> if scheme = Some "http" then 80 else 443
          in
          if port <= 0 || port > 65535 then Error "fetch URL has an invalid port"
          else Ok (host, port)
  with _ -> Error "fetch URL could not be parsed"

let parse_octet value =
  match int_of_string_opt value with
  | Some octet when octet >= 0 && octet <= 255 -> Some octet
  | _ -> None

let ipv4_octets address =
  match String.split_on_char '.' address with
  | [a; b; c; d] -> (
    match parse_octet a, parse_octet b, parse_octet c, parse_octet d with
    | Some a, Some b, Some c, Some d -> Some [a; b; c; d]
    | _ -> None)
  | _ -> None

let allowed_public_ipv4 address =
  match ipv4_octets address with
  | Some [0; _; _; _] | Some [10; _; _; _] | Some [127; _; _; _]
  | Some [169; 254; _; _] | Some [192; 168; _; _]
  | Some [224; _; _; _] | Some [240; _; _; _] -> false
  | Some [100; second; _; _] when second >= 64 && second <= 127 -> false
  | Some [172; second; _; _] when second >= 16 && second <= 31 -> false
  | Some [192; 0; 2; _] | Some [198; 51; 100; _] | Some [203; 0; 113; _] -> false
  | Some _ -> true
  | None -> false

let resolved_public_ipv4 host =
  try
    let infos = Unix.getaddrinfo host "0" [] in
    let addresses =
      List.filter_map
        (fun info ->
          match info.Unix.ai_addr with
          | Unix.ADDR_INET (address, _) -> (
            let text = Unix.string_of_inet_addr address in
            match ipv4_octets text with Some _ -> Some text | None -> None)
          | _ -> None)
        infos
    in
    if addresses = [] then Error "fetch host has no IPv4 address"
    else if List.exists (fun address -> not (allowed_public_ipv4 address)) addresses then
      Error "fetch host resolves to a non-public address"
    else Ok addresses
  with Unix.Unix_error (error, _, _) ->
    Error ("fetch host could not be resolved: " ^ Unix.error_message error)

type detailed_output = {
  output : Tool.output;
  response_id : string option;
  text : string;
  url : string;
}

type detailed_result = {
  url : string;
  output : (detailed_output, string) result;
}

let execute_detailed ~url =
  let url = String.trim url in
  if url = "" || not (Web.valid_http_scheme url) then
    Error "fetch URL must use http or https"
  else
    let* host, port = url_parts url in
    let* addresses = resolved_public_ipv4 host in
    let curl =
      match Sys.getenv_opt "CURL" with
      | Some curl -> curl
      | None -> "/usr/bin/curl"
    in
    let* curl = Tool.validate_executable curl in
    let* pandoc = Tool.validate_executable "/usr/bin/pandoc" in
    let* timeout = Tool.validate_executable "/usr/bin/timeout" in
    let* html_path = Tool.temp_file "ocaml-agent-fetch" ".html" in
    let* text_path = Tool.temp_file "ocaml-agent-fetch" ".txt" in
    let* error_path = Tool.temp_file "ocaml-agent-fetch-error" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove html_path; remove text_path; remove error_path)
      (fun () ->
        let resolve_arguments =
          List.flatten
            (List.map
               (fun address -> ["--resolve"; Printf.sprintf "%s:%d:%s" host port address])
               addresses)
        in
        let curl_arguments =
          [curl; "--silent"; "--show-error"; "--fail"; "--location";
           "--max-redirs"; "0"; "--proto-redir"; "=http,https"; "--max-time"; "30";
           "--max-filesize"; "5242880"; "--output"; html_path]
          @ resolve_arguments @ [url]
        in
        let curl_command = String.concat " " (List.map Filename.quote curl_arguments) in
        let status = Sys.command (curl_command ^ " 2>" ^ Filename.quote error_path) in
        if status <> 0 then Error (status_error status error_path)
        else
          let* html_size = file_size html_path in
          if html_size > 5_242_880 then Error "fetched content exceeds 5 MiB"
          else
            let pandoc_arguments =
              [timeout; "--kill-after=5"; "30"; pandoc; "--from=html"; "--to=plain";
               "--output"; text_path; html_path]
            in
            let pandoc_command = String.concat " " (List.map Filename.quote pandoc_arguments) in
            let status = Sys.command (pandoc_command ^ " 2>" ^ Filename.quote error_path) in
            if status <> 0 then Error (status_error status error_path)
            else
              let* content = read_text text_path in
              let truncated = Web.truncate content 30000 in
              let output =
                if String.length content > 30000 then truncated ^ "\n...[truncated]"
                else truncated
              in
              let response_id =
                match Search_store.save_fetch ~url ~text:output with
                | Ok id -> Some id
                | Error _ -> None
              in
              let stdout =
                match response_id with
                | Some id -> output ^ "\n\nResponse ID: " ^ id
                | None -> output
              in
              Ok
                { output = { Tool.stdout = stdout; stderr = ""; exit_code = 0 };
                  response_id; text = output; url })

let execute ~url =
  match execute_detailed ~url with
  | Ok detailed -> Ok detailed.output
  | Error error -> Error error

let details_for_results items =
  let url_details item =
    match item.output with
    | Ok detailed ->
      `Assoc
        ["url", `String item.url; "title", `String "";
         "content", `String detailed.text; "error", `Null]
    | Error error ->
      `Assoc
        ["url", `String item.url; "title", `String ""; "content", `String "";
         "error", `String error]
  in
  let response_id =
    match items with
    | [{ output = Ok detailed; _ }] -> (
      match detailed.response_id with
      | Some id -> `String id
      | None -> `Null)
    | _ -> `Null
  in
  `Assoc ["responseId", response_id; "urls", `List (List.map url_details items)]

let details (detailed : detailed_output) =
  details_for_results [{ url = detailed.url; output = Ok detailed }]

let combined_response_id ~query items =
  let successful =
    List.filter_map
      (fun item ->
        match item.output with
        | Ok detailed -> Some (item.url, detailed.text)
        | Error _ -> None)
      items
  in
  let combined_url =
    match successful with
    | (url, _) :: _ -> url
    | [] -> query
  in
  match successful with
  | [] -> None
  | _ ->
    let text =
      String.concat "\n\n"
        (List.map (fun (url, text) -> "URL: " ^ url ^ "\n" ^ text) successful)
    in
    (match Search_store.save_fetch ~url:combined_url ~text with
     | Ok id -> Some id
     | Error _ -> None)

let combined_details_for_results ~query items =
  let response_id =
    match combined_response_id ~query items with
    | Some id -> `String id
    | None -> `Null
  in
  match details_for_results items with
  | `Assoc fields ->
    `Assoc
      (List.map
         (fun (name, value) ->
           if name = "responseId" then name, response_id else name, value)
         fields)
  | details -> details

let execute_many_detailed ~urls =
  List.map (fun url -> { url; output = execute_detailed ~url }) urls

let execute_many ~urls =
  if urls = [] then Error "at least one URL is required"
  else
    let results =
      List.map
        (fun item ->
          let output =
            match item.output with
            | Ok detailed -> Ok detailed.output
            | Error error -> Error error
          in
          item.url, output)
        (execute_many_detailed ~urls)
    in
    let sections =
      List.map
        (fun (url, result) ->
          match result with
          | Ok output -> Printf.sprintf "URL: %s\n%s" url output.Tool.stdout
          | Error error -> Printf.sprintf "URL: %s\nError: %s" url error)
        results
    in
    let errors =
      List.filter_map
        (fun (url, result) ->
          match result with
          | Ok _ -> None
          | Error error -> Some (Printf.sprintf "%s: %s" url error))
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
    Ok
      { Tool.stdout = String.concat "\n\n" sections;
        stderr = String.concat "; " errors;
        exit_code = if succeeded then 0 else 1 }
