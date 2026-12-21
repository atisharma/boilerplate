type message = {
  role : string;
  content : Yojson.Basic.t;
  tool_call_id : string option;
  tool_name : string option;
  tool_calls : Yojson.Basic.t list;
  details : Yojson.Basic.t option;
}

let ( let* ) = Result.bind

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with
  | Some (`String value) -> Some value
  | _ -> None

let text_content text =
  `List [`Assoc ["type", `String "text"; "text", `String text]]

let compaction_prefix = "The conversation history before this point was compacted into the following summary:\n\n<summary>\n"
let compaction_suffix = "\n</summary>"
let branch_prefix = "The following is a summary of a branch that this conversation came back from:\n\n<summary>\n"
let branch_suffix = "\n</summary>"

let tool_calls_from_content content =
  match content with
  | `List blocks ->
    List.filter
      (fun block ->
        match field "type" block with
        | Some (`String "toolCall") -> true
        | _ -> false)
      blocks
  | _ -> []

let message_entry entry =
  match field "message" (Session.json entry) with
  | None -> Error "message entry has no message object"
  | Some message -> (
    match string_field "role" message with
    | None -> Error "message entry has no role"
    | Some role ->
      let content =
        match field "content" message with
        | Some content -> content
        | None when role = "system" -> `String ""
        | None -> `List []
      in
      let tool_calls = tool_calls_from_content content in
      let tool_call_id = string_field "toolCallId" message in
      let tool_name = string_field "toolName" message in
      let details =
        match field "details" message with
        | Some details -> Some details
        | None -> None
      in
      Ok (Some { role; content; tool_call_id; tool_name; tool_calls; details }))

let compaction_message entry =
  match string_field "summary" (Session.json entry) with
  | None -> Error "compaction entry has no summary"
  | Some summary ->
    Ok
      (Some
         { role = "user"; content = text_content (compaction_prefix ^ summary ^ compaction_suffix);
           tool_call_id = None; tool_name = None; tool_calls = []; details = None })

let custom_message entry =
  let content =
    match field "content" (Session.json entry) with
    | Some content -> content
    | None -> `List []
  in
  Ok
    (Some
       { role = "user"; content; tool_call_id = None; tool_name = None; tool_calls = [];
         details = None })

let branch_summary_message entry =
  match string_field "summary" (Session.json entry) with
  | None -> Error "branch summary entry has no summary"
  | Some summary ->
    Ok
      (Some
         { role = "user"; content = text_content (branch_prefix ^ summary ^ branch_suffix);
           tool_call_id = None; tool_name = None; tool_calls = []; details = None })

let entry_message entry =
  match entry.Session.kind with
  | "message" -> message_entry entry
  | "compaction" -> compaction_message entry
  | "custom_message" -> custom_message entry
  | "branch_summary" -> branch_summary_message entry
  | _ -> Ok None

let rec collect acc = function
  | [] -> Ok (List.rev acc)
  | entry :: rest -> (
    match entry_message entry with
    | Error error -> Error error
    | Ok None -> collect acc rest
    | Ok (Some message) -> collect (message :: acc) rest)

let messages session =
  let* entries = Session.context_entries session in
  collect [] entries
