type config = {
  provider : string;
  model_id : string;
  base_url : string;
  host : string;
  port : int;
  addresses : string list;
  api_key : string option;
}

type tool_call = {
  id : string;
  name : string;
  arguments : Yojson.Basic.t;
}

type response = {
  text : string;
  tool_calls : tool_call list;
}

let ( let* ) = Result.bind

let allowed_models =
  ["ninfer-jupiter/nemochonk-nano"; "muse-jupiter/muse-glimmer-1.5-30b";
   "llamacpp-eos/qwen4-35b-a3b"]

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with
  | Some (`String value) -> Some value
  | _ -> None

let read_text path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> Ok (really_input_string channel (in_channel_length channel)))
  with Sys_error message -> Error message

let write_text path text =
  try
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out channel)
      (fun () ->
        output_string channel text;
        Unix.chmod path 0o600);
    Ok ()
  with Sys_error message -> Error message

let parse_document text =
  try Ok (Yojson.Basic.from_string text)
  with Yojson.Json_error message -> Error message

let split_provider_model value =
  match String.split_on_char '/' value with
  | [provider; model] when provider <> "" && model <> "" -> Ok (provider, model)
  | _ -> Error "model must be written as provider/model"

let find_model_config models model_id =
  match models with
  | `List entries ->
    List.find_opt (fun entry -> string_field "id" entry = Some model_id) entries
  | _ -> None

let starts_with prefix value =
  let length = String.length prefix in
  length <= String.length value && String.sub value 0 length = prefix

let parse_port value =
  match int_of_string_opt value with
  | Some port when port > 0 && port <= 65535 -> Some port
  | _ -> None

let authority_parts authority =
  if authority = "" || String.contains authority '@' then
    Error "model baseUrl has an empty host or userinfo"
  else if authority.[0] = '[' then (
    match String.index_opt authority ']' with
    | Some index ->
      let rest = String.sub authority (index + 1) (String.length authority - index - 1) in
      if rest = "" then Ok (String.sub authority 1 (index - 1), None)
      else if rest.[0] <> ':' then Error "model baseUrl has trailing junk after the IPv6 host"
      else (
        match parse_port (String.sub rest 1 (String.length rest - 1)) with
        | Some port -> Ok (String.sub authority 1 (index - 1), Some port)
        | None -> Error "model baseUrl has an invalid port")
    | None -> Error "model baseUrl has an unterminated IPv6 host")
  else
    let colon_count =
      let rec count index total =
        if index = String.length authority then total
        else count (index + 1) (total + if authority.[index] = ':' then 1 else 0)
      in
      count 0 0
    in
    if colon_count > 1 then Error "model baseUrl requires brackets around IPv6 hosts"
    else
      match String.index_opt authority ':' with
      | Some index -> (
        match parse_port (String.sub authority (index + 1) (String.length authority - index - 1)) with
        | Some port -> Ok (String.sub authority 0 index, Some port)
        | None -> Error "model baseUrl has an invalid port")
      | None -> Ok (authority, None)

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

let allowed_ip address =
  if address = "::1" then true
  else
    match ipv4_octets address with
    | Some [127; _; _; _] -> true
    | Some [10; _; _; _] -> true
    | Some [172; second; _; _] when second >= 16 && second <= 31 -> true
    | Some [192; 168; _; _] -> true
    | _ -> false

let resolved_addresses host =
  try
    let infos = Unix.getaddrinfo host "0" [] in
    let addresses =
      List.filter_map
        (fun info ->
          match info.Unix.ai_addr with
          | Unix.ADDR_INET (address, _) -> Some (Unix.string_of_inet_addr address)
          | _ -> None)
        infos
    in
    if addresses = [] then Error "model host did not resolve to an IP address"
    else Ok addresses
  with Unix.Unix_error (error, _, _) ->
    Error ("model host could not be resolved: " ^ Unix.error_message error)

let resolve_base_url url =
  let scheme_length =
    if starts_with "http://" url then 7
    else if starts_with "https://" url then 8
    else 0
  in
  if scheme_length = 0 then Error "model baseUrl must use http or https"
  else
    let remainder = String.sub url scheme_length (String.length url - scheme_length) in
    let authority_end =
      match String.index_opt remainder '/' with
      | Some index -> index
      | None -> String.length remainder
    in
    let authority = String.sub remainder 0 authority_end in
    let* host, port = authority_parts authority in
    let host = String.lowercase_ascii host in
    let port =
      match port with
      | Some port -> port
      | None -> if scheme_length = 7 then 80 else 443
    in
    let* addresses = resolved_addresses host in
    if List.for_all allowed_ip addresses then Ok (host, port, addresses)
    else Error "model baseUrl must resolve only to loopback or private-network addresses"

let validate_base_url url =
  let* _ = resolve_base_url url in
  Ok ()

let required_string name json =
  match string_field name json with
  | Some value -> Ok value
  | None -> Error (Printf.sprintf "missing string field %s" name)

let load ~path ~provider_model =
  let* provider, model_id = split_provider_model provider_model in
  if not (List.mem provider_model allowed_models) then
    Error "model is not in the configured local allowlist"
  else
    let* text = read_text path in
    let* document = parse_document text in
    let* providers =
      match field "providers" document with
      | Some (`Assoc providers) -> Ok providers
      | _ -> Error "models.json has no providers object"
    in
    let* provider_config =
      match List.assoc_opt provider providers with
      | Some config -> Ok config
      | None -> Error "model provider is not present in models.json"
    in
    let* model =
      match field "models" provider_config with
      | Some models -> (
        match find_model_config models model_id with
        | Some model -> Ok model
        | None -> Error "model is not present in the provider configuration")
      | _ -> Error "model provider has no models array"
    in
    let* base_url =
      match string_field "baseUrl" model with
      | Some url -> Ok url
      | None -> required_string "baseUrl" provider_config
    in
    let* host, port, addresses = resolve_base_url base_url in
    let api_key = string_field "apiKey" provider_config in
    Ok { provider; model_id; base_url; host; port; addresses; api_key }

let rec map_result f = function
  | [] -> Ok []
  | value :: rest -> (
    match f value with
    | Error error -> Error error
    | Ok mapped -> (
      match map_result f rest with
      | Error error -> Error error
      | Ok mapped_rest -> Ok (mapped :: mapped_rest)))

let is_tool_call_block block =
  match field "type" block with
  | Some (`String "toolCall") -> true
  | _ -> false

let api_tool_call block =
  let* id = required_string "id" block in
  let* name = required_string "name" block in
  if id = "" || name = "" then Error "tool call id and name must be non-empty"
  else
    let* arguments =
      match field "arguments" block with
      | Some (`String text) -> parse_document text
      | Some arguments -> Ok arguments
      | None -> Error "tool call block has no arguments"
    in
  Ok
    (`Assoc
      ["id", `String id; "type", `String "function";
       "function", `Assoc ["name", `String name;
                           "arguments", `String (Yojson.Basic.to_string arguments)]])

let api_content (message : Context.message) =
  if message.Context.tool_calls = [] then message.Context.content
  else
    match message.Context.content with
    | `List blocks ->
      `List (List.filter (fun block -> not (is_tool_call_block block)) blocks)
    | content -> content

let validate_tool_call_blocks blocks =
  let rec loop seen = function
    | [] -> Ok ()
    | block :: rest -> (
      let* id = required_string "id" block in
      let* name = required_string "name" block in
      if id = "" || name = "" then Error "tool call id and name must be non-empty"
      else if List.mem id seen then Error (Printf.sprintf "duplicate tool call id %s" id)
      else loop (id :: seen) rest)
  in
  loop [] blocks

let api_message (message : Context.message) =
  if message.Context.tool_call_id <> None && message.Context.tool_calls <> [] then
    Error "message has both a tool result id and tool calls"
  else
    match message.Context.tool_call_id with
    | Some id -> (
      let* content = Content.text (`Assoc ["content", api_content message]) in
      let fields =
        ["role", `String "tool"; "content", `String content;
         "tool_call_id", `String id]
      in
    let fields =
      match message.Context.tool_name with
      | Some name -> fields @ ["name", `String name]
      | None -> fields
    in
    Ok (`Assoc fields))
  | None when message.Context.tool_calls <> [] ->
    let* () = validate_tool_call_blocks message.Context.tool_calls in
    let* calls = map_result api_tool_call message.Context.tool_calls in
    let content =
      match api_content message with
      | `List [] -> `String ""
      | content -> content
    in
    Ok
      (`Assoc
        ["role", `String "assistant"; "content", content; "tool_calls", `List calls])
  | None ->
    Ok (`Assoc ["role", `String message.Context.role; "content", message.Context.content])

let request_json config messages tools =
  let* messages = map_result api_message messages in
  let fields =
    ["model", `String config.model_id; "messages", `List messages; "stream", `Bool false]
  in
  let fields = if tools = [] then fields else fields @ ["tools", `List tools] in
  Ok (`Assoc fields)

let parse_tool_call value =
  let* id = required_string "id" value in
  let* function_ =
    match field "function" value with
    | Some function_ -> Ok function_
    | None -> Error "tool call has no function object"
  in
  let* name = required_string "name" function_ in
  let* arguments =
    match field "arguments" function_ with
    | Some (`String text) -> parse_document text
    | Some arguments -> Ok arguments
    | None -> Error "tool call has no arguments"
  in
  Ok { id; name; arguments }

let validate_tool_calls calls =
  let rec loop seen = function
    | [] -> Ok ()
    | call :: rest ->
      if call.id = "" || call.name = "" then
        Error "tool call id and name must be non-empty"
      else if List.mem call.id seen then
        Error (Printf.sprintf "duplicate tool call id %s" call.id)
      else loop (call.id :: seen) rest
  in
  loop [] calls

let parse_response response =
  let* document = parse_document response in
  match field "choices" document with
  | Some (`List (choice :: _)) -> (
    match field "message" choice with
    | Some message -> (
      let* text =
        match field "content" message with
        | None | Some `Null -> Ok ""
        | Some _ -> Content.text message
      in
      let* tool_calls =
        match field "tool_calls" message with
        | None | Some `Null -> Ok []
        | Some (`List calls) -> map_result parse_tool_call calls
        | _ -> Error "model response tool_calls must be an array"
      in
      let* () = validate_tool_calls tool_calls in
      Ok { text; tool_calls })
    | None -> Error "model response choice has no message")
  | _ -> Error "model response has no choices"

let remove path = try Sys.remove path with Sys_error _ -> ()

let forbidden_command_character c =
  List.mem c
    [';'; '&'; '|'; '<'; '>'; '`'; '$'; '('; ')'; '{'; '}'; '['; ']'; '*'; '?'; '~'; '#';
     '\\'; '\''; '"'; '\n'; '\r']

let contains_forbidden_character word =
  let rec loop index =
    index < String.length word
    && (forbidden_command_character word.[index] || loop (index + 1))
  in
  loop 0

let credential_words raw =
  let words = String.split_on_char ' ' raw |> List.filter (fun word -> word <> "") in
  if words = [] then Error "credential command is empty"
  else if List.exists contains_forbidden_character words then
    Error "credential command contains unsupported shell syntax"
  else Ok words

let resolve_api_key = function
  | None -> Ok None
  | Some raw when String.length raw > 0 && raw.[0] = '!' ->
    let output_path = Filename.temp_file "ocaml-agent-key" ".txt" in
    let error_path = Filename.temp_file "ocaml-agent-key-error" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove output_path; remove error_path)
      (fun () ->
        let* words = credential_words (String.sub raw 1 (String.length raw - 1)) in
        let command =
          String.concat " "
            (List.map Filename.quote (["timeout"; "--kill-after=5"; "30"] @ words))
        in
        let status =
          Sys.command
            (command ^ " > " ^ Filename.quote output_path ^ " 2>" ^ Filename.quote error_path)
        in
        if status <> 0 then
          let* error = read_text error_path in
          Error
            (Printf.sprintf "credential command failed with status %d: %s" status
               (String.trim error))
        else
          let* key = read_text output_path in
          let key = String.trim key in
          if key = "" then Error "credential command returned an empty key"
          else Ok (Some key))
  | Some raw -> Ok (Some raw)

let timeout_from_env name default =
  match Sys.getenv_opt name with
  | None -> Ok default
  | Some value -> (
    match int_of_string_opt value with
    | Some seconds when seconds > 0 -> Ok seconds
    | _ -> Error (name ^ " must be a positive integer"))

let complete_detailed config ~messages ~tools =
  let request_path = Filename.temp_file "ocaml-agent-request" ".json" in
  let headers_path = Filename.temp_file "ocaml-agent-headers" ".txt" in
  let response_path = Filename.temp_file "ocaml-agent-response" ".json" in
  let error_path = Filename.temp_file "ocaml-agent-error" ".txt" in
  let paths = [request_path; headers_path; response_path; error_path] in
  Fun.protect
    ~finally:(fun () -> List.iter remove paths)
    (fun () ->
      let* request = request_json config messages tools in
      let* () = write_text request_path (Yojson.Basic.to_string request) in
      let* api_key = resolve_api_key config.api_key in
      let escape value =
        let buffer = Buffer.create (String.length value) in
        String.iter
          (fun c ->
            match c with
            | '\\' -> Buffer.add_string buffer "\\\\"
            | '"' -> Buffer.add_string buffer "\\\""
            | '\n' -> Buffer.add_string buffer "\\n"
            | '\r' -> Buffer.add_string buffer "\\r"
            | c -> Buffer.add_char buffer c)
          value;
        Buffer.contents buffer
      in
      let header name value = "header = \"" ^ escape (name ^ ": " ^ value) ^ "\"\n" in
      let authorization =
        match api_key with
        | Some key -> header "Authorization" ("Bearer " ^ key)
        | None -> ""
      in
      let* () =
        write_text headers_path (header "Content-Type" "application/json" ^ authorization)
      in
      let curl =
        match Sys.getenv_opt "CURL" with
        | Some curl -> curl
        | None -> "curl"
      in
      let* connect_timeout = timeout_from_env "OCAML_AGENT_MODEL_CONNECT_TIMEOUT" 10 in
      let* total_timeout = timeout_from_env "OCAML_AGENT_MODEL_TIMEOUT" 300 in
      let resolve_args =
        List.flatten
          (List.map
             (fun address ->
               let host =
                 if String.contains config.host ':' then "[" ^ config.host ^ "]"
                 else config.host
               in
               let address =
                 if String.contains address ':' then "[" ^ address ^ "]" else address
               in
               ["--resolve"; Filename.quote (Printf.sprintf "%s:%d:%s" host config.port address)])
             config.addresses)
      in
      let command =
        String.concat " "
          ([Filename.quote curl; "--silent"; "--show-error"; "--fail"; "--request"; "POST";
            "--connect-timeout"; string_of_int connect_timeout;
            "--max-time"; string_of_int total_timeout;
            "--config"; Filename.quote headers_path;
            "--data-binary"; Filename.quote ("@" ^ request_path);
            "--output"; Filename.quote response_path]
           @ resolve_args
           @ [Filename.quote (config.base_url ^ "/chat/completions")])
        ^ " 2>" ^ Filename.quote error_path
      in
      let status = Sys.command command in
      if status <> 0 then
        let* error = read_text error_path in
        Error (Printf.sprintf "model request failed with status %d: %s" status error)
      else
        let* response = read_text response_path in
        parse_response response)

let complete config ~messages =
  let* response = complete_detailed config ~messages ~tools:[] in
  Ok response.text
