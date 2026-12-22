let ( let* ) = Result.bind

let nothing_to_compact = "nothing to compact"
let is_nothing_to_compact error = error = nothing_to_compact

type plan = {
  first_kept_entry_id : string;
  summary : string;
}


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
  let length = String.length normalized in
  if length <= 300 then normalized
  else
    let rec safe_cut index =
      if index <= 0 then 0
      else
        let code = Char.code normalized.[index] in
        if code land 0xc0 = 0x80 then safe_cut (index - 1) else index
    in
    let cut = safe_cut 297 in
    String.sub normalized 0 cut ^ "..."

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

let summarize messages previous =
  let user_lines =
    messages
    |> List.filter (fun (_, role, _) -> role = "user")
    |> take_last 15
    |> List.map (fun (_, _, text) -> "- " ^ one_line text)
  in
  let transcript_lines =
    messages
    |> take_last 120
    |> List.map (fun (_, role, text) -> Printf.sprintf "- [%s] %s" role (one_line text))
  in
  let fresh =
    [section "[User Messages]" user_lines; section "[Transcript]" transcript_lines]
    |> List.filter (fun section -> section <> "")
    |> String.concat "\n\n"
  in
  match previous with
  | None | Some "" -> fresh
  | Some previous -> previous ^ "\n\n" ^ fresh

let compact_all messages previous =
  Ok { first_kept_entry_id = ""; summary = summarize messages previous }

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
      if keep = 0 then compact_all messages previous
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
        if before = [] then compact_all messages previous
        else
          let kept_entry, _, _ = List.nth messages cut in
          (match kept_entry.Session.id with
           | None -> Error "kept entry has no id"
           | Some first_kept_entry_id ->
             Ok
               { first_kept_entry_id;
                 summary = summarize before previous })
