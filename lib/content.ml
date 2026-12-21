let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let role message =
  match field "role" message with
  | Some (`String role) -> Some role
  | _ -> None

let block_text block =
  match field "type" block with
  | Some (`String "text") -> (
    match field "text" block with
    | Some (`String text) -> Ok text
    | _ -> Error "text content block has no text")
  | Some (`String "thinking") -> (
    match field "thinking" block with
    | Some (`String text) -> Ok ("> Thinking\n> " ^ text)
    | _ -> Error "thinking content block has no thinking text")
  | Some (`String "toolCall") ->
    let name =
      match field "name" block with
      | Some (`String name) -> name
      | _ -> "unknown"
    in
    let arguments =
      match field "arguments" block with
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
  match field "content" message with
  | Some content -> content_text content
  | None -> Error "message has no content"
