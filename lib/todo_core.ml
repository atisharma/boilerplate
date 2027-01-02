let ( let* ) = Result.bind

let max_text_bytes = 4096
let max_id_bytes = 256

let errorf format = Printf.ksprintf (fun message -> Error message) format

let validate_single_line name max_bytes value =
  if value = "" then errorf "%s must be non-empty" name
  else if String.contains value '\n' || String.contains value '\r' then
    errorf "%s must be a single line" name
  else if String.length value > max_bytes then
    errorf "%s exceeds %d bytes" name max_bytes
  else if String.trim value = "" then errorf "%s must not be whitespace-only" name
  else Ok value

let validate_text = validate_single_line "text" max_text_bytes
let validate_id = validate_single_line "id" max_id_bytes

type status = Pending | In_progress | Completed | Cancelled

let status_to_string = function
  | Pending -> "pending"
  | In_progress -> "in_progress"
  | Completed -> "completed"
  | Cancelled -> "cancelled"

let status_of_string = function
  | "pending" -> Ok Pending
  | "in_progress" -> Ok In_progress
  | "completed" -> Ok Completed
  | "cancelled" -> Ok Cancelled
  | s -> errorf "unknown status %S" s

type item = {
  todo_id : string;
  text : string;
  status : status;
  sequence : int;
}

let item_of_json json =
  let* todo_id =
    match Util.field "todoId" json with
    | Some (`String value) -> Ok value
    | _ -> Error "todo entry missing todoId"
  in
  let* text =
    match Util.field "text" json with
    | Some (`String value) -> Ok value
    | _ -> Error "todo entry missing text"
  in
  let* status_str =
    match Util.field "status" json with
    | Some (`String value) -> Ok value
    | _ -> Error "todo entry missing status"
  in
  let* status = status_of_string status_str in
  let* sequence =
    match Util.field "sequence" json with
    | Some (`Int value) -> Ok value
    | _ -> Error "todo entry missing sequence"
  in
  Ok { todo_id; text; status; sequence }

let current_items ?(skip_invalid = false) entries =
  let rec loop acc = function
    | [] -> Ok acc
    | entry :: rest ->
      if entry.Session.kind <> "todo" then loop acc rest
      else (
        match item_of_json (Session.json entry) with
        | Error _ when skip_invalid -> loop acc rest
        | Error error -> Error error
        | Ok item ->
          let existing =
            List.find_opt (fun (i : item) -> i.todo_id = item.todo_id) acc
          in
          (match existing with
           | Some current when current.sequence >= item.sequence -> loop acc rest
           | _ ->
             let acc =
               List.filter (fun (i : item) -> i.todo_id <> item.todo_id) acc
               @ [ item ]
             in
             loop acc rest))
  in
  loop [] entries

let max_open_section_bytes = 4000

let render_open items =
  let open_items =
    List.filter
      (fun (i : item) -> i.status = Pending || i.status = In_progress)
      items
  in
  if open_items = [] then ""
  else
    let sorted =
      List.sort (fun (a : item) (b : item) -> compare a.sequence b.sequence)
        open_items
    in
    let lines =
      List.map
        (fun (i : item) ->
          Printf.sprintf "- [%s] %s: %s" (status_to_string i.status) i.todo_id
            i.text)
        sorted
    in
    let header = "\n\n## Open Todo Items\n" in
    let truncation_reserve = 50 in
    let rec take_within_budget acc budget = function
      | [] -> List.rev acc
      | line :: rest ->
        let line_len = String.length line + 1 in
        if budget < line_len then List.rev acc
        else take_within_budget (line :: acc) (budget - line_len) rest
    in
    let budget =
      max_open_section_bytes - String.length header - truncation_reserve
    in
    let kept = take_within_budget [] budget lines in
    let truncated =
      if List.length kept < List.length lines then
        Printf.sprintf "\n... (truncated, %d more item(s))\n"
          (List.length lines - List.length kept)
      else ""
    in
    header ^ String.concat "\n" kept ^ truncated

let render items =
  let active =
    List.filter (fun (i : item) -> i.status <> Cancelled) items
  in
  if active = [] then "Todo list is empty.\n"
  else
    let sorted =
      List.sort (fun (a : item) (b : item) -> compare a.sequence b.sequence)
        active
    in
    String.concat ""
      (List.map
         (fun (i : item) ->
           Printf.sprintf "- [%s] %s: %s\n" (status_to_string i.status) i.todo_id
             i.text)
         sorted)
