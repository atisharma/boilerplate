
let role message =
  match Util.field "role" message with
  | Some (`String role) -> Some role
  | _ -> None

let block_text block =
  match Util.field "type" block with
  | Some (`String "text") -> (
    match Util.field "text" block with
    | Some (`String text) -> Ok text
    | _ -> Error "text content block has no text")
  | Some (`String "thinking") -> (
    match Util.field "thinking" block with
    | Some (`String text) -> Ok ("> Thinking\n> " ^ text)
    | _ -> Error "thinking content block has no thinking text")
  | Some (`String "image") -> (
    match Image.of_json block with
    | Error error -> Error error
    | Ok image -> Ok (Image.placeholder image))
  | Some (`String "toolCall") ->
    let name =
      match Util.field "name" block with
      | Some (`String name) -> name
      | _ -> "unknown"
    in
    let arguments =
      match Util.field "arguments" block with
      | Some arguments -> Yojson.Basic.to_string arguments
      | None -> "{}"
    in
    Ok (Printf.sprintf "> [toolCall: %s %s]" name arguments)
  | Some (`String kind) ->
    Ok (Printf.sprintf "> [content block: %s %s]" kind (Yojson.Basic.to_string block))
  | _ -> Ok ("> [content block without type " ^ Yojson.Basic.to_string block ^ "]")

let content_text json =
  match json with
  | `String text -> Ok text
  | `List blocks ->
    let rec loop acc = function
      | [] -> Ok (String.concat "\n\n" (List.rev acc))
      | block :: rest -> (
        match block_text block with
        | Error error -> Error error
        | Ok text -> loop (text :: acc) rest)
    in
    loop [] blocks
  | _ -> Error "message content must be a string or an array"

let text message =
  match Util.field "content" message with
  | Some content -> content_text content
  | None -> Error "message has no content"

let is_thinking_block block =
  match Util.field "type" block with
  | Some (`String ("thinking" | "reasoning" | "redacted_thinking")) -> true
  | _ -> false

let rec first_nonempty_string_field names json =
  match names with
  | [] -> None
  | name :: rest -> (
    match Util.field name json with
    | Some (`String value) when value <> "" -> Some value
    | _ -> first_nonempty_string_field rest json)

let thinking_block_text block =
  match Util.field "type" block with
  | Some (`String "redacted_thinking") -> None
  | Some (`String ("thinking" | "reasoning")) ->
    first_nonempty_string_field
      ["thinking"; "reasoning_content"; "reasoning"; "text"] block
  | _ -> None

let thinking_of_message message =
  let field_thinking =
    first_nonempty_string_field ["reasoning_content"; "reasoning"] message
  in
  let block_thinking =
    match Util.field "content" message with
    | Some (`List blocks) ->
      List.filter_map thinking_block_text blocks
      |> List.filter (fun text -> text <> "")
    | _ -> []
  in
  match field_thinking with
  | Some field -> Some field
  | None -> (
    match block_thinking with
    | [] -> None
    | blocks -> Some (String.concat "" blocks))

let answer_content content =
  match content with
  | `List blocks ->
    `List (List.filter (fun block -> not (is_thinking_block block)) blocks)
  | content -> content

let answer_text message =
  match Util.field "content" message with
  | Some content -> content_text (answer_content content)
  | None -> Error "message has no content"

let display_content content = Image.safe_content content
let estimation_content content = Image.safe_content content
