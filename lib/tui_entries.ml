module Markdown = Tui_markdown
module State = Tui_state

type item = { id : string; role : string; preview : string }
type row = { entry : item; depth : int; child_count : int; expanded : bool }
type selector = {
  items : item array;
  rows : row array;
  expanded : string list;
  selected : int;
  top : int;
  height : int;
}

let ( let* ) = Result.bind

let message_role (entry : Session.entry) =
  if entry.Session.kind <> "message" then None
  else
    match Util.field "message" (Session.json entry) with
    | Some message -> (
      match Util.field "role" message with
      | Some (`String role) -> Some role
      | _ -> None)
    | None -> None

let message_text entry =
  match Util.field "message" (Session.json entry) with
  | Some message -> (
    match Util.field "content" message with
    | Some content -> State.content_texts content
    | None -> [])
  | None -> []

let is_whitespace code =
  (code >= 0x09 && code <= 0x0d) || code = 0x20 || code = 0x85
  || code = 0xa0 || code = 0x1680
  || (code >= 0x2000 && code <= 0x200a)
  || code = 0x2028 || code = 0x2029 || code = 0x202f
  || code = 0x205f || code = 0x3000

let normalise_bytes text =
  let buffer = Buffer.create (String.length text) in
  let pending_space = ref false in
  let rec loop index =
    if index < String.length text then
      let code = Char.code text.[index] in
      if code < 32 || code = 127 || (code < 128 && is_whitespace code) then (
        if Buffer.length buffer > 0 then pending_space := true;
        loop (index + 1))
      else (
        if !pending_space then Buffer.add_char buffer ' ';
        pending_space := false;
        Buffer.add_char buffer text.[index];
        loop (index + 1))
  in
  loop 0;
  Buffer.contents buffer |> String.trim

let normalise_utf8 text =
  let decoded = Zed_string.of_utf8 text in
  let buffer = Buffer.create (String.length text) in
  let pending_space = ref false in
  List.iter
    (fun uchar ->
      let code = Uchar.to_int uchar in
      if code < 32 || code = 127 || (code >= 128 && code <= 159)
         || is_whitespace code
      then (if Buffer.length buffer > 0 then pending_space := true)
      else (
        if !pending_space then Buffer.add_char buffer ' ';
        pending_space := false;
        Buffer.add_string buffer
          (Zed_char.to_utf8 (Zed_char.unsafe_of_uChar uchar))))
    (Zed_string.to_raw_list decoded);
  Buffer.contents buffer |> String.trim

let normalise text =
  try normalise_utf8 text with _ -> normalise_bytes text

let truncate limit text =
  let limit = max 0 limit in
  if Markdown.display_width text <= limit then text
  else if limit <= 3 then Markdown.clip ~offset:0 ~width:limit text
  else Markdown.clip ~offset:0 ~width:(limit - 3) text ^ "..."

let make_preview texts =
  let text = normalise (String.concat " " texts) in
  truncate 100 text

let load ~session_dir ~id =
  let* session = Store.read ~session_dir ~id in
  let* path = Session.active_path session in
  let items =
    List.filter_map
      (fun entry ->
        if entry.Session.kind <> "message" then None
        else
          match entry.Session.id, message_role entry with
          | Some entry_id, Some role
            when role = "user" || role = "assistant" ->
            let preview = make_preview (message_text entry) in
            Some ({ id = entry_id; role; preview } : item)
          | _ -> None)
      path
  in
  Ok items

type turn = { root : item; children : item list }

let build_turns items =
  let flush acc = function
    | None -> acc
    | Some turn -> { turn with children = List.rev turn.children } :: acc
  in
  let rec loop acc current = function
    | [] -> List.rev (flush acc current)
    | entry :: rest when entry.role = "user" ->
      loop (flush acc current) (Some { root = entry; children = [] }) rest
    | entry :: rest -> (
      match current with
      | Some turn when turn.root.role = "user" ->
        loop acc (Some { turn with children = entry :: turn.children }) rest
      | _ ->
        loop (flush acc current) (Some { root = entry; children = [] }) rest)
  in
  loop [] None items

let rows_of items expanded =
  build_turns (Array.to_list items)
  |> List.concat_map (fun turn ->
       let entry = turn.root in
       let is_expanded = List.mem entry.id expanded in
       let root =
         { entry; depth = 0; child_count = List.length turn.children;
           expanded = is_expanded }
       in
       root
       :: (if is_expanded then
             List.map
               (fun entry ->
                 { entry; depth = 1; child_count = 0; expanded = false })
               turn.children
           else []))
  |> Array.of_list

let clamp_select ~height (selector : selector) selected =
  let count = Array.length selector.rows in
  let height = max 1 height in
  if count = 0 then { selector with selected = 0; top = 0; height }
  else
    let selected = max 0 (min (count - 1) selected) in
    let top =
      if selected < selector.top then selected
      else if selected >= selector.top + height then selected - height + 1
      else selector.top
    in
    let top = max 0 (min top (max 0 (count - height))) in
    { selector with selected; top; height }

let rebuild (selector : selector) =
  let previous = selector.selected in
  let previous_id =
    if previous >= 0 && previous < Array.length selector.rows then
      Some selector.rows.(previous).entry.id
    else None
  in
  let rows = rows_of selector.items selector.expanded in
  let selected =
    match previous_id with
    | Some id ->
      let rec find index =
        if index >= Array.length rows then previous
        else if rows.(index).entry.id = id then index
        else find (index + 1)
      in
      find 0
    | None -> previous
  in
  clamp_select ~height:selector.height { selector with rows } selected

let selector ~height items =
  let items = Array.of_list items in
  let rows = rows_of items [] in
  let initial =
    { items; rows; expanded = []; selected = 0; top = 0; height = max 1 height }
  in
  clamp_select ~height initial (Array.length rows - 1)

let move ~height delta (selector : selector) =
  clamp_select ~height selector (selector.selected + delta)

let selected_row (selector : selector) =
  let count = Array.length selector.rows in
  if selector.selected < 0 || selector.selected >= count then None
  else Some selector.rows.(selector.selected)

let selected selector = Option.map (fun row -> row.entry) (selected_row selector)

let expand (selector : selector) =
  match selected_row selector with
  | Some row when row.child_count > 0 && not row.expanded ->
    rebuild { selector with expanded = row.entry.id :: selector.expanded }
  | _ -> selector

let collapse (selector : selector) =
  match selected_row selector with
  | Some row when row.expanded ->
    rebuild
      { selector with
        expanded =
          List.filter (fun id -> id <> row.entry.id) selector.expanded }
  | _ -> selector

let toggle selector =
  match selected_row selector with
  | Some row when row.child_count > 0 && row.expanded -> collapse selector
  | Some row when row.child_count > 0 -> expand selector
  | _ -> selector

let default_title =
  "select entry (Up/Down or j/k, PageUp/PageDown, Right expand, Left collapse, Enter, Esc):"

let safe_text text =
  Markdown.sanitize text |> String.split_on_char '\n' |> String.concat "\\n"

let span ?(style = Markdown.default_style) text =
  { Markdown.text = text; style }

let row_text (row : row) is_selected =
  let tree_marker =
    if row.child_count > 0 && not row.expanded then "+ "
    else if row.child_count > 0 && row.expanded then "- "
    else "  "
  in
  (if is_selected then "> " else "  ")
  ^ String.make (2 * row.depth) ' '
  ^ tree_marker
  ^ row.entry.role ^ " " ^ row.entry.id ^ " " ^ row.entry.preview

let selector_lines ?title (selector : selector) ~width =
  let width = max 0 width in
  let title = match title with Some title -> title | None -> default_title in
  let title_style = { Markdown.default_style with bold = true } in
  let title_line = [ span ~style:title_style (truncate width (safe_text title)) ] in
  let count = Array.length selector.rows in
  let height = max 1 selector.height in
  let rec rows index remaining acc =
    if remaining <= 0 || index >= count then List.rev acc
    else
      let row = selector.rows.(index) in
      let text = row_text row (index = selector.selected) in
      rows (index + 1) (remaining - 1)
        ([ span (truncate width (safe_text text)) ] :: acc)
  in
  title_line :: rows (max 0 selector.top) height []
