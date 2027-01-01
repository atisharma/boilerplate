type message = {
  role : string;
  content : Yojson.Basic.t;
  tool_call_id : string option;
  tool_name : string option;
  tool_calls : Yojson.Basic.t list;
  details : Yojson.Basic.t option;
  thinking : string option;
}

let ( let* ) = Result.bind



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
        match Util.field "type" block with
        | Some (`String "toolCall") -> true
        | _ -> false)
      blocks
  | _ -> []

let message_entry entry =
  match Util.field "message" (Session.json entry) with
  | None -> Error "message entry has no message object"
  | Some message -> (
    match Util.string_field "role" message with
    | None -> Error "message entry has no role"
    | Some role ->
      let content =
        match Util.field "content" message with
        | Some content -> content
        | None when role = "system" -> `String ""
        | None -> `List []
      in
      let tool_calls = tool_calls_from_content content in
      let tool_call_id = Util.string_field "toolCallId" message in
      let tool_name = Util.string_field "toolName" message in
      let details =
        match Util.field "details" message with
        | Some details -> Some details
        | None -> None
      in
      let* () =
        match content with
        | `String _ | `List _ ->
          Result.map ignore (Image.validate_message_content ~role content)
        | _ -> Error "message content must be a string or an array"
      in
      let content = Content.answer_content content in
      let thinking =
        if role = "assistant" then Content.thinking_of_message message else None
      in
      Ok
        (Some
           { role; content; tool_call_id; tool_name; tool_calls; details; thinking }))

let compaction_message entry =
  match Util.string_field "summary" (Session.json entry) with
  | None -> Error "compaction entry has no summary"
  | Some summary ->
    Ok
      (Some
         { role = "user"; content = text_content (compaction_prefix ^ summary ^ compaction_suffix);
           tool_call_id = None; tool_name = None; tool_calls = []; details = None;
           thinking = None })

let custom_message entry =
  let content =
    match Util.field "content" (Session.json entry) with
    | Some content -> content
    | None -> `List []
  in
  let* () =
    Result.map ignore (Image.validate_custom_content content)
  in
  Ok
    (Some
       { role = "user"; content; tool_call_id = None; tool_name = None; tool_calls = [];
         details = None; thinking = None })

let branch_summary_message entry =
  match Util.string_field "summary" (Session.json entry) with
  | None -> Error "branch summary entry has no summary"
  | Some summary ->
    Ok
      (Some
         { role = "user"; content = text_content (branch_prefix ^ summary ^ branch_suffix);
           tool_call_id = None; tool_name = None; tool_calls = []; details = None;
           thinking = None })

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

let clean_message message =
  let report = ref Hidden_unicode.empty in
  let clean_string value =
    let value, current = Hidden_unicode.clean ~coordinate:"message-field" value in
    report := Hidden_unicode.combine !report current;
    value
  in
  let clean_json_value value =
    let value, current = Hidden_unicode.clean_json value in
    report := Hidden_unicode.combine !report current;
    value
  in
  let message =
    { role = clean_string message.role;
      content = clean_json_value message.content;
      tool_call_id = Option.map clean_string message.tool_call_id;
      tool_name = Option.map clean_string message.tool_name;
      tool_calls = List.map clean_json_value message.tool_calls;
      details = Option.map clean_json_value message.details;
      thinking = Option.map clean_string message.thinking }
  in
  message, !report

let messages_with_report session =
  let* entries = Session.context_entries session in
  let* messages = collect [] entries in
  let report = ref session.Session.hidden_unicode in
  let messages =
    List.map
      (fun message ->
        let message, current = clean_message message in
        if session.Session.hidden_unicode = Hidden_unicode.empty then
          report := Hidden_unicode.combine !report current;
        message)
      messages
  in
  Ok (messages, !report)

let messages session = Result.map fst (messages_with_report session)

let max_tool_result_summary_chars = 300

let one_line text =
  let normalized =
    String.map
      (fun character ->
        match character with
        | '\n' | '\r' | '\t' -> ' '
        | character -> character)
      text
    |> String.split_on_char ' '
    |> List.filter (fun word -> word <> "")
    |> String.concat " "
  in
  Util.clip_utf8 normalized max_tool_result_summary_chars

let first_line text =
  match String.index_opt text '\n' with
  | None -> text
  | Some index -> String.sub text 0 index

let content_text content =
  match Content.text (`Assoc ["content", content]) with
  | Ok text -> text
  | Error _ -> Yojson.Basic.to_string content

let tool_result_summary (message : message) =
  let summary_from_details =
    match message.details with
    | Some details -> (
      match Util.field "summary" details with
      | Some (`String summary) when String.trim summary <> "" -> Some summary
      | _ -> None)
    | None -> None
  in
  match summary_from_details with
  | Some summary -> one_line summary
  | None ->
    let tool_name =
      match message.tool_name with
      | Some name -> name
      | None -> "toolResult"
    in
    one_line (tool_name ^ ": " ^ first_line (content_text message.content))

let compact_tool_result (message : message) =
  if message.role <> "toolResult" then message
  else { message with content = text_content (tool_result_summary message) }

let user_indices messages =
  let rec loop index acc = function
    | [] -> List.rev acc
    | message :: rest ->
      let acc = if message.role = "user" then index :: acc else acc in
      loop (index + 1) acc rest
  in
  loop 0 [] messages

let compact_old_tool_results ~keep_recent_turns messages =
  let keep_recent_turns = max 0 keep_recent_turns in
  let users = user_indices messages in
  let boundary =
    if keep_recent_turns = 0 || users = [] then List.length messages
    else
      let user_count = List.length users in
      List.nth users (max 0 (user_count - keep_recent_turns))
  in
  let rec split index old = function
    | [] -> List.rev old, []
    | message :: rest when index < boundary ->
      split (index + 1) (message :: old) rest
    | remaining -> List.rev old, remaining
  in
  let old, recent = split 0 [] messages in
  List.map compact_tool_result old @ recent
