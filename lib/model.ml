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

type capability = {
  config : config;
  complete : messages:Context.message list -> (string, string) result;
  complete_detailed :
    on_text_delta:(string -> unit) ->
    messages:Context.message list -> tools:Yojson.Basic.t list ->
    (response, string) result;
}

let ( let* ) = Result.bind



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
    List.find_opt (fun entry -> Util.string_field "id" entry = Some model_id) entries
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
    let* addresses = Net.resolve_addresses ~kind:"model" host in
    if List.for_all Net.is_loopback_or_private addresses then Ok (host, port, addresses)
    else Error "model baseUrl must resolve only to loopback or private-network addresses"

let validate_base_url url =
  let* _ = resolve_base_url url in
  Ok ()

let required_string name json =
  match Util.string_field name json with
  | Some value -> Ok value
  | None -> Error (Printf.sprintf "missing string field %s" name)

let load ~path ~provider_model =
  let* provider, model_id = split_provider_model provider_model in
  let* text = Util.read_text path in
  let* document = parse_document text in
  let* providers =
      match Util.field "providers" document with
      | Some (`Assoc providers) -> Ok providers
      | _ -> Error "models.json has no providers object"
  in
  let* provider_config =
      match List.assoc_opt provider providers with
      | Some config -> Ok config
      | None -> Error "model provider is not present in models.json"
  in
  let* model =
      match Util.field "models" provider_config with
      | Some models -> (
        match find_model_config models model_id with
        | Some model -> Ok model
        | None -> Error "model is not present in the provider configuration")
      | _ -> Error "model provider has no models array"
  in
  let* base_url =
      match Util.string_field "baseUrl" model with
      | Some url -> Ok url
      | None -> required_string "baseUrl" provider_config
  in
  let* host, port, addresses = resolve_base_url base_url in
  let api_key = Util.string_field "apiKey" provider_config in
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
  match Util.field "type" block with
  | Some (`String "toolCall") -> true
  | _ -> false

let api_tool_call block =
  let* id = required_string "id" block in
  let* name = required_string "name" block in
  if id = "" || name = "" then Error "tool call id and name must be non-empty"
  else
    let* arguments =
      match Util.field "arguments" block with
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
    ["model", `String config.model_id; "messages", `List messages; "stream", `Bool true]
  in
  let fields = if tools = [] then fields else fields @ ["tools", `List tools] in
  Ok (`Assoc fields)

let parse_tool_call value =
  let* id = required_string "id" value in
  let* function_ =
    match Util.field "function" value with
    | Some function_ -> Ok function_
    | None -> Error "tool call has no function object"
  in
  let* name = required_string "name" function_ in
  let* arguments =
    match Util.field "arguments" function_ with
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
  match Util.field "choices" document with
  | Some (`List (choice :: _)) -> (
    match Util.field "message" choice with
    | Some message -> (
      let* text =
        match Util.field "content" message with
        | None | Some `Null -> Ok ""
        | Some _ -> Content.text message
      in
      let* tool_calls =
        match Util.field "tool_calls" message with
        | None | Some `Null -> Ok []
        | Some (`List calls) -> map_result parse_tool_call calls
        | _ -> Error "model response tool_calls must be an array"
      in
      let* () = validate_tool_calls tool_calls in
      Ok { text; tool_calls })
    | None -> Error "model response choice has no message")
  | _ -> Error "model response has no choices"

type tool_call_fragment = {
  index : int;
  id : string;
  name : string;
  arguments : string;
}

let merge_tool_call_fragment fragments fragment =
  if List.exists (fun existing -> existing.index = fragment.index) fragments then
    List.map
      (fun existing ->
        if existing.index <> fragment.index then existing
        else
          { existing with
            id =
              if existing.id <> "" then existing.id else fragment.id;
            name =
              if existing.name <> "" then existing.name else fragment.name;
            arguments = existing.arguments ^ fragment.arguments })
      fragments
  else fragments @ [fragment]

let is_stream_body body =
  let rec loop = function
    | [] -> false
    | line :: rest ->
      let line = String.trim line in
      if String.starts_with ~prefix:"data:" line then true
      else loop rest
  in
  loop (String.split_on_char '\n' body)

type stream_parser = {
  feed_chunk : string -> (unit, string) result;
  finish : unit -> (response, string) result;
}

let make_stream_parser ~on_text_delta =
  let text = Buffer.create 256 in
  let fragments_ref = ref [] in
  let done_seen = ref false in
  let data_lines = ref [] in
  let pending_line = Buffer.create 256 in
  let process_event () =
    match List.rev !data_lines with
    | [] -> Ok ()
    | lines ->
      data_lines := [];
      let payload = String.concat "\n" lines in
      if String.trim payload = "[DONE]" then (done_seen := true; Ok ())
      else
        let* document = parse_document payload in
        match Util.field "choices" document with
        | Some (`List (choice :: _)) -> (
          match Util.field "delta" choice with
          | Some delta -> (
            let* () =
              match Util.field "content" delta with
              | None | Some `Null -> Ok ()
              | Some (`String chunk) ->
                Buffer.add_string text chunk;
                if chunk <> "" then on_text_delta chunk;
                Ok ()
              | Some _ -> Error "streaming chunk delta content must be a string"
            in
            let* () =
              match Util.field "tool_calls" delta with
              | None | Some `Null -> Ok ()
              | Some (`List calls) ->
                List.fold_left
                  (fun acc call ->
                    match Util.field "index" call with
                    | Some (`Int index) ->
                      let function_ = Util.field "function" call in
                      let id = match Util.string_field "id" call with Some id -> id | None -> "" in
                      let name =
                        match function_ with
                        | Some function_ ->
                          (match Util.string_field "name" function_ with
                           | Some name -> name
                           | None -> "")
                        | None -> ""
                      in
                      let arguments =
                        match function_ with
                        | Some function_ ->
                          (match Util.field "arguments" function_ with
                           | Some (`String arguments) -> arguments
                           | _ -> "")
                        | None -> ""
                      in
                      (match acc with
                       | Ok fragments ->
                         Ok (merge_tool_call_fragment fragments { index; id; name; arguments })
                       | Error _ as acc -> acc)
                    | _ -> Error "streaming tool call fragment has no index")
                  (Ok !fragments_ref) calls
                |> (fun result ->
                      match result with
                      | Ok fragments -> fragments_ref := fragments; Ok ()
                      | Error _ as error -> error)
              | Some _ -> Error "streaming chunk delta tool_calls must be an array"
            in
            Ok ())
          | None -> Error "streaming chunk choice has no delta")
        | _ -> Error "streaming chunk has no choices"
  in
  let process_line line =
    let line =
      if String.length line > 0 && line.[String.length line - 1] = '\r' then
        String.sub line 0 (String.length line - 1)
      else line
    in
    if line = "" then process_event ()
    else if line.[0] = ':' then Ok ()
    else if String.starts_with ~prefix:"data:" line then (
      let payload = String.sub line 5 (String.length line - 5) in
      let payload =
        if String.length payload > 0 && payload.[0] = ' ' then
          String.sub payload 1 (String.length payload - 1)
        else payload
      in
      data_lines := payload :: !data_lines;
      Ok ())
    else Ok ()
  in
  let feed_chunk chunk =
    if !done_seen then Ok ()
    else
      let rec loop offset =
        if !done_seen || offset >= String.length chunk then Ok ()
        else
          match String.index_from_opt chunk offset '\n' with
          | None ->
            Buffer.add_substring pending_line chunk offset
              (String.length chunk - offset);
            Ok ()
          | Some newline ->
            Buffer.add_substring pending_line chunk offset (newline - offset);
            let line = Buffer.contents pending_line in
            Buffer.clear pending_line;
            let* () = process_line line in
            loop (newline + 1)
      in
      loop 0
  in
  let finish () =
    let* () =
      if !done_seen then Ok ()
      else if Buffer.length pending_line > 0 then (
        let line = Buffer.contents pending_line in
        Buffer.clear pending_line;
        process_line line)
      else Ok ()
    in
    let* () = if !done_seen then Ok () else process_event () in
    let* () =
      if !done_seen then Ok () else Error "streaming response ended without [DONE]"
    in
    let fragments =
      List.sort (fun a b -> compare a.index b.index) !fragments_ref
    in
    let* calls =
      List.fold_left
        (fun acc fragment ->
          match acc with
          | Error _ as acc -> acc
          | Ok calls ->
            if fragment.id = "" || fragment.name = "" then
              Error "streamed tool call id and name must be non-empty"
            else
              let* arguments = parse_document fragment.arguments in
              Ok
                ({ id = fragment.id; name = fragment.name; arguments }
                 :: calls))
        (Ok []) fragments
      |> Result.map List.rev
    in
    let* () = validate_tool_calls calls in
    Ok { text = Buffer.contents text; tool_calls = calls }
  in
  { feed_chunk; finish }

let parse_stream_response ~on_text_delta body =
  let parser = make_stream_parser ~on_text_delta in
  let* () = parser.feed_chunk body in
  parser.finish ()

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
        let* status =
          Process.run ~stdout:output_path ~stderr:error_path
            (["timeout"; "--kill-after=5"; "30"] @ words)
        in
        if status <> 0 then
          let* error = Util.read_text error_path in
          Error
            (Printf.sprintf "credential command failed with status %d: %s" status
               (String.trim error))
        else
          let* key = Util.read_text output_path in
          let key = String.trim key in
          if key = "" then Error "credential command returned an empty key"
          else Ok (Some key))
  | Some raw -> Ok (Some raw)



let complete_detailed_with_config ~on_text_delta config ~messages ~tools =
  let request_path = Filename.temp_file "ocaml-agent-request" ".json" in
  let headers_path = Filename.temp_file "ocaml-agent-headers" ".txt" in
  let error_path = Filename.temp_file "ocaml-agent-error" ".txt" in
  let paths = [request_path; headers_path; error_path] in
  Fun.protect
    ~finally:(fun () -> List.iter remove paths)
    (fun () ->
      let response = Buffer.create 256 in
      let stream_parser = ref None in
      let parse_error = ref None in
      let feed_parser parser chunk =
        match !parse_error with
        | Some _ -> ()
        | None -> (
          match parser.feed_chunk chunk with
          | Ok () -> ()
          | Error error -> parse_error := Some error)
      in
      let on_stdout chunk =
        Buffer.add_string response chunk;
        match !stream_parser with
        | Some parser -> feed_parser parser chunk
        | None ->
          let body = Buffer.contents response in
          if is_stream_body body then (
            let parser = make_stream_parser ~on_text_delta in
            stream_parser := Some parser;
            feed_parser parser body)
      in
      let* request = request_json config messages tools in
      let* () = Util.write_text ~chmod:0o600 request_path (Yojson.Basic.to_string request) in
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
        Util.write_text ~chmod:0o600 headers_path (header "Content-Type" "application/json" ^ authorization)
      in
      let curl =
        match Sys.getenv_opt "CURL" with
        | Some curl -> curl
        | None -> "curl"
      in
      let* connect_timeout =
        Util.timeout_seconds ~env:"OCAML_AGENT_MODEL_CONNECT_TIMEOUT" ~default:10
      in
      let* total_timeout =
        Util.timeout_seconds ~env:"OCAML_AGENT_MODEL_TIMEOUT" ~default:300
      in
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
               ["--resolve"; Printf.sprintf "%s:%d:%s" host config.port address])
             config.addresses)
      in
      let arguments =
        [curl; "--silent"; "--show-error"; "--fail"; "--no-buffer"; "--request"; "POST";
         "--connect-timeout"; string_of_int connect_timeout;
         "--max-time"; string_of_int total_timeout;
         "--config"; headers_path;
         "--data-binary"; "@" ^ request_path;
         "--output"; "/dev/stdout"]
        @ resolve_args
        @ [config.base_url ^ "/chat/completions"]
      in
      let* status = Process.run ~stderr:error_path ~on_stdout arguments in
      if status <> 0 then
        let* error = Util.read_text error_path in
        Error (Printf.sprintf "model request failed with status %d: %s" status error)
      else
        match !parse_error with
        | Some error -> Error error
        | None -> (
          match !stream_parser with
          | Some parser -> parser.finish ()
          | None ->
            let body = Buffer.contents response in
            if is_stream_body body then
              parse_stream_response ~on_text_delta body
            else parse_response body))

let complete_with_config config ~messages =
  let* response =
    complete_detailed_with_config ~on_text_delta:(fun _ -> ()) config ~messages ~tools:[]
  in
  Ok response.text

let complete_detailed ~on_text_delta config ~messages ~tools =
  complete_detailed_with_config ~on_text_delta config ~messages ~tools

let make_openai_compatible config =
  { config;
    complete = complete_with_config config;
    complete_detailed =
      (fun ~on_text_delta ~messages ~tools ->
        complete_detailed_with_config ~on_text_delta config ~messages ~tools) }

let complete config ~messages = complete_with_config config ~messages

let load_capability ~path ~provider_model =
  let* config = load ~path ~provider_model in
  Ok (make_openai_compatible config)
