open Notty

let safe_text text =
  Tui_markdown.sanitize text |> String.split_on_char '\n' |> String.concat "\\n"

let span ?(style=Tui_markdown.default_style) text =
  { Tui_markdown.text = safe_text text; style }

let header_style = function
  | Tui_state.User -> { Tui_markdown.default_style with bold = true; tone = User }
  | Assistant -> { Tui_markdown.default_style with bold = true; tone = Assistant }
  | Tool_result -> { Tui_markdown.default_style with bold = true; tone = Tool }
  | Thinking -> { Tui_markdown.default_style with tone = Thinking }
  | Error -> { Tui_markdown.default_style with bold = true; tone = Error }
  | Notice -> Tui_markdown.default_style

let header_text = function
  | Tui_state.User -> "user: "
  | Assistant -> "assistant: "
  | Tool_result -> "tool_result: "
  | Thinking -> "thinking: "
  | Error -> "error: "
  | Notice -> ""

let transcript_lines state ~width =
  let width = max 1 width in
  List.concat_map
    (fun entry ->
      let header = header_text entry.Tui_state.kind in
      let header_lines =
        if header = "" then []
        else [ [ span ~style:(header_style entry.kind) header ] ]
      in
      header_lines @ Tui_markdown.render entry.Tui_state.text)
    (Tui_state.visible_entries state)
  |> Tui_markdown.wrap_lines ~width

let optional number = match number with Some value -> string_of_int value | None -> "?"
let profile state = Option.value state.Tui_state.profile ~default:"-"

let footer_lines state ~image_count ~width =
  let width = max 1 width in
  let queue =
    match state.Tui_state.pending_total with
    | Some total -> total
    | None -> state.pending_steer + state.pending_follow_up + state.pending_clear
  in
  let first =
    [ span ~style:{ Tui_markdown.default_style with bold = true } "session:";
      span state.session_id;
      span "  model:";
      span state.model;
      span "  profile:";
      span (profile state);
      span "  thinking:";
      span state.thinking ]
    @ (if state.active then
         [ span "  ";
           span ~style:{ Tui_markdown.default_style with bold = true; tone = Error }
             "STREAMING" ]
       else [])
  in
  let second =
    [ span "tokens:";
      span (optional state.total_tokens);
      span "  prompt:";
      span (optional state.prompt_tokens);
      span "  completion:";
      span (optional state.completion_tokens);
      span "  context:";
      span (optional state.context_messages);
      span "  pending queue total:";
      span (string_of_int queue);
      span "  image count:";
      span (string_of_int image_count) ]
  in
  List.map
    (fun line -> Tui_markdown.wrap ~width line |> List.hd)
    [ first; second ]

let take_lines height lines =
  let rec take remaining acc = function
    | [] -> List.rev acc
    | _ when remaining = 0 -> List.rev acc
    | line :: rest -> take (remaining - 1) (line :: acc) rest
  in
  take height [] lines

let drop_lines count lines =
  let rec drop remaining lines =
    if remaining = 0 then lines
    else match lines with [] -> [] | _ :: rest -> drop (remaining - 1) rest
  in
  drop (max 0 count) lines

let viewport ~top ~height lines =
  let height = max 0 height in
  let visible = take_lines height (drop_lines top lines) in
  let padding = List.init (height - List.length visible) (fun _ -> []) in
  visible @ padding

let scroll_offset ~total_lines ~height ~offset =
  let maximum = max 0 (total_lines - max 0 height) in
  max 0 (min maximum offset)

let editor_lines editor ~width ~height =
  let width = max 1 width in
  let height = max 1 height in
  let source = Tui_editor.lines editor in
  let cursor_line, cursor_column = Tui_editor.cursor_coordinates editor in
  let cursor_line = max 0 (min (List.length source - 1) cursor_line) in
  let cursor_column = max 0 cursor_column in
  let top = if cursor_line < height then 0 else cursor_line - height + 1 in
  let visible = take_lines height (drop_lines top source) in
  let rec build source_index row acc cursor = function
    | [] -> List.rev acc, cursor
    | line :: rest ->
      let prefix = if source_index = 0 then "> " else "  " in
      let prefix_width = Tui_markdown.display_width prefix in
      let available = max 1 (width - prefix_width) in
      let offset =
        if source_index = cursor_line then max 0 (cursor_column - available + 1)
        else 0
      in
      let clipped = Tui_markdown.clip ~offset ~width:available line in
      let output =
        [ span ~style:{ Tui_markdown.default_style with bold = true; tone = User } prefix;
          span clipped ]
      in
      let cursor =
        if source_index = cursor_line then
          Some (min (width - 1) (prefix_width + cursor_column - offset), row)
        else cursor
      in
      build (source_index + 1) (row + 1) (output :: acc) cursor rest
  in
  let lines, cursor = build top 0 [] None visible in
  let padding = List.init (height - List.length lines) (fun _ -> []) in
  lines @ padding, cursor

let selector_lines selector ~current_id ~width =
  let width = max 1 width in
  let title =
    [ span ~style:{ Tui_markdown.default_style with bold = true }
        "resume session (Up/Down, PageUp/PageDown, Enter, Esc):" ]
  in
  let selected_id =
    match Tui_sessions.selected selector with
    | Some info -> Some info.Tui_sessions.id
    | None -> None
  in
  let rows =
    Tui_sessions.visible selector
    |> List.map (fun info ->
         let marker = if info.Tui_sessions.id = current_id then "*" else " " in
         let selected = if Some info.Tui_sessions.id = selected_id then "> " else "  " in
         let detail =
           if info.readable then Option.value info.cwd ~default:info.detail
           else "unreadable: " ^ info.detail
         in
         let text = marker ^ selected ^ info.id ^ "  " ^ detail in
         [ span
             ~style:(if info.readable then Tui_markdown.default_style
                     else { Tui_markdown.default_style with tone = Error })
             text ])
  in
  ([ title ] @ rows) |> Tui_markdown.wrap_lines ~width

let attribute style =
  let open Notty.A in
  let color =
    match style.Tui_markdown.tone with
    | Default -> empty
    | Heading -> fg lightcyan
    | Quote -> fg lightblack
    | Link -> fg lightblue
    | Error -> fg lightred
    | Tool -> fg cyan
    | Thinking -> fg lightmagenta
    | User -> fg lightgreen
    | Assistant -> fg lightwhite
  in
  let color = if style.code then fg yellow else color in
  let color = if style.bold then st bold ++ color else color in
  if style.italic then st italic ++ color else color

let line_image ~width line =
  let width = max 1 width in
  if line = [] then I.void width 1
  else
    List.map
      (fun (span : Tui_markdown.span) ->
        try I.string (attribute span.style) (safe_text span.text)
        with _ -> I.string Notty.A.empty "[invalid text]")
      line
    |> I.hcat |> I.hsnap ~align:`Left width

let lines_image ~width lines = List.map (line_image ~width) lines |> I.vcat
