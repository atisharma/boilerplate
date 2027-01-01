let ( let* ) = Result.bind

let nothing_to_compact = "nothing to compact"
let is_nothing_to_compact error = error = nothing_to_compact

let recovery_note =
  "Recovery: use session_search and session_read to retrieve raw entries omitted by compaction; entry ids identify raw session entries."

let max_summary_chars = 16_000
let max_previous_summary_chars = 4_000
let max_one_line_chars = 200
let summary_separator = "\n\n"
let summary_suffix = summary_separator ^ recovery_note
let omitted_middle_marker = "\n[... omitted middle ...]\n"

let max_summary_body_chars = max_summary_chars - Util.utf8_length summary_suffix

let head_tail_excerpt text limit =
  if Util.utf8_length text <= limit then text
  else if limit <= Util.utf8_length omitted_middle_marker then
    Util.clip_utf8 omitted_middle_marker limit
  else
    let available = limit - Util.utf8_length omitted_middle_marker in
    let head_limit = available / 2 in
    let tail_limit = available - head_limit in
    Util.utf8_prefix text head_limit ^ omitted_middle_marker
    ^ Util.utf8_suffix text tail_limit

let entry_reference entry =
  match entry.Session.id with
  | Some id -> Printf.sprintf " (entry %s)" id
  | None -> ""

let rec strip_trailing_recovery_note summary =
  let trimmed = String.trim summary in
  if String.ends_with ~suffix:recovery_note trimmed then
    strip_trailing_recovery_note
      (String.sub trimmed 0 (String.length trimmed - String.length recovery_note))
  else trimmed

let scrub_recovery_note text =
  let note_length = String.length recovery_note in
  let buffer = Buffer.create (String.length text) in
  let rec loop index =
    if index >= String.length text then ()
    else if
      index + note_length <= String.length text
      && String.sub text index note_length = recovery_note
    then (
      Buffer.add_string buffer "[recovery note omitted]";
      loop (index + note_length))
    else (
      Buffer.add_char buffer text.[index];
      loop (index + 1))
  in
  loop 0;
  Buffer.contents buffer

let finalize_summary summary =
  let body = String.trim (scrub_recovery_note summary) in
  if body = "" then ""
  else
    let body = head_tail_excerpt body max_summary_body_chars in
    body ^ summary_suffix

let handoff_prompt =
  "Rewrite the draft conversation summary below as a concise handoff brief for the agent continuing this work.\n\n\
   Keep the brief under 14,000 characters. Keep exact paths, commands, identifiers, errors, and numbers. Preserve unfinished goals and the concrete next step. Do not invent facts, do not call tools, and return only the brief.\n\n\
   Use these headings when they have content:\n\
   ## Goals\n\
   ## Done and Working (Do Not Redo)\n\
   ## Tried and Rejected (Do Not Retry)\n\
   ## Findings\n\
   ## Files and State\n\
   ## Open Todo Items\n\
   ## Next Step\n\
   If the draft contains an ## Open Todo Items section, copy it verbatim into the brief."

type plan = {
  first_kept_entry_id : string;
  summary : string;
}

let handoff_request plan =
  let draft =
    strip_trailing_recovery_note plan.summary |> scrub_recovery_note |> String.trim
  in
  handoff_prompt ^ "\n\n<draft_summary>\n" ^ draft ^ "\n</draft_summary>"


let message_info entry =
  if entry.Session.kind <> "message" then Ok None
  else
    match Util.field "message" (Session.json entry) with
    | None -> Error "message entry has no message object"
    | Some message ->
      let role =
        match Content.role message with
        | Some role -> role
        | None -> "unknown"
      in
      let* text = Content.answer_text message in
      Ok (Some (entry, role, text))

let rec message_infos acc = function
  | [] -> Ok (List.rev acc)
  | entry :: rest -> (
    match message_info entry with
    | Error error -> Error error
    | Ok None -> message_infos acc rest
    | Ok (Some info) -> message_infos (info :: acc) rest)

let previous_summary entries =
  let rec find = function
    | [] -> None
    | entry :: _ when entry.Session.kind = "compaction" -> (
      match Util.field "summary" (Session.json entry) with
      | Some (`String summary) -> Some summary
      | _ -> None)
    | _ :: rest -> find rest
  in
  find (List.rev entries)

let one_line text =
  let normalized =
    String.map
      (fun c ->
        match c with
        | '\n' | '\r' | '\t' -> ' '
        | c -> c)
      text
    |> String.split_on_char ' '
    |> List.filter (fun word -> word <> "")
    |> String.concat " "
  in
  Util.clip_utf8 normalized max_one_line_chars

let take_last count values =
  let length = List.length values in
  let start = max 0 (length - count) in
  let rec drop index = function
    | [] -> []
    | _ :: rest when index > 0 -> drop (index - 1) rest
    | rest -> rest
  in
  drop start values

let section title lines =
  if lines = [] then ""
  else title ^ "\n" ^ String.concat "\n" lines

let is_extract_header line =
  line = "[User Messages]" || line = "[Transcript]"

let strip_extract_sections text =
  let rec loop acc = function
    | [] -> String.concat "\n" (List.rev acc)
    | line :: _ when is_extract_header line -> String.concat "\n" (List.rev acc)
    | line :: rest -> loop (line :: acc) rest
  in
  String.split_on_char '\n' text |> loop [] |> String.trim

let summarize messages previous =
  let user_lines =
    messages
    |> List.filter (fun (_, role, _) -> role = "user")
    |> take_last 8
    |> List.map (fun (entry, _, text) -> "- " ^ one_line text ^ entry_reference entry)
  in
  let transcript_lines =
    messages
    |> take_last 40
    |> List.map (fun (entry, role, text) ->
      Printf.sprintf "- [%s] %s%s" role (one_line text) (entry_reference entry))
  in
  let fresh =
    [section "[User Messages]" user_lines; section "[Transcript]" transcript_lines]
    |> List.filter (fun section -> section <> "")
    |> String.concat "\n\n"
    |> scrub_recovery_note
    |> fun text -> Util.clip_utf8 text max_summary_body_chars
  in
  let previous_body =
    match previous with
    | None -> ""
    | Some previous ->
      scrub_recovery_note (strip_trailing_recovery_note previous)
      |> strip_extract_sections
  in
  let previous_excerpt =
    head_tail_excerpt previous_body max_previous_summary_chars
  in
  let combined =
    if previous_excerpt = "" then fresh
    else if fresh = "" then previous_excerpt
    else
      let fresh_limit =
        max 0
          (max_summary_body_chars - Util.utf8_length previous_excerpt
         - Util.utf8_length summary_separator)
      in
      let fresh = Util.clip_utf8 fresh fresh_limit in
      if fresh = "" then previous_excerpt
      else previous_excerpt ^ summary_separator ^ fresh
  in
  finalize_summary combined

let compact_all messages previous =
  Ok { first_kept_entry_id = ""; summary = summarize messages previous }

let strip_open_todos_section text =
  let marker = "## Open Todo Items" in
  let lines = String.split_on_char '\n' text in
  let normalize line =
    let len = String.length line in
    let rec trim_end i =
      if i <= 0 then 0
      else
        match line.[i - 1] with
        | '\r' | ' ' | '\t' -> trim_end (i - 1)
        | _ -> i
    in
    let end_idx = trim_end len in
    String.sub line 0 end_idx
  in
  let rec process in_section acc = function
    | [] -> List.rev acc
    | line :: rest ->
      let nline = normalize line in
      let is_marker = nline = marker in
      let is_heading =
        String.length nline >= 3 && String.sub nline 0 3 = "## "
      in
      if is_marker then process true acc rest
      else if in_section && is_heading then process false (line :: acc) rest
      else if in_section then process true acc rest
      else process false (line :: acc) rest
  in
  let kept = process false [] lines in
  String.concat "\n" kept

let with_open_todos session summary =
  let* active = Session.active_path session in
  let* items = Todo_core.current_items active in
  let section = Todo_core.render_open items in
  let body = strip_trailing_recovery_note summary in
  let body = scrub_recovery_note body in
  let body = strip_open_todos_section body in
  let body = String.trim body in
  let combined = if section = "" then body else body ^ section in
  Ok (finalize_summary combined)

let plan session ~keep_user_turns =
  let* context = Session.context_entries session in
  let* messages = message_infos [] context in
  let previous = previous_summary context in
  if List.length messages <= 2 then Error nothing_to_compact
  else
    let user_indices =
      List.mapi (fun index (_, role, _) -> if role = "user" then Some index else None) messages
      |> List.filter_map (fun value -> value)
    in
    if user_indices = [] then Error nothing_to_compact
    else
      let keep = max 0 keep_user_turns in
      let target = List.length user_indices - keep in
      if keep = 0 then
        let* plan = compact_all messages previous in
        let* summary = with_open_todos session plan.summary in
        Ok { plan with summary }
      else if target <= 0 then Error nothing_to_compact
      else
        let cut = List.nth user_indices target in
        let rec take count values =
          if count <= 0 then []
          else
            match values with
            | [] -> []
            | value :: rest -> value :: take (count - 1) rest
        in
        let before = take cut messages in
        let kept_entry, _, _ = List.nth messages cut in
        (match kept_entry.Session.id with
         | None -> Error "kept entry has no id"
         | Some first_kept_entry_id ->
           let summary = summarize before previous in
           let* summary = with_open_todos session summary in
           Ok { first_kept_entry_id; summary })
