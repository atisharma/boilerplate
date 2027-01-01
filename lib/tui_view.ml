open Notty

let safe_text text =
  Tui_markdown.sanitize text |> String.split_on_char '\n' |> String.concat "\\n"

let format_elapsed seconds =
  let seconds = max 0.0 seconds in
  let total_seconds = int_of_float (floor (seconds +. 0.5)) in
  if seconds < 60.0 then Printf.sprintf "%ds" total_seconds
  else if seconds < 3600.0 then
    Printf.sprintf "%dm%ds" (total_seconds / 60) (total_seconds mod 60)
  else
    Printf.sprintf "%dh%dm%ds" (total_seconds / 3600)
      ((total_seconds mod 3600) / 60) (total_seconds mod 60)

let span ?(style=Tui_markdown.default_style) text =
  { Tui_markdown.text = safe_text text; style }

let plain_content_lines style text =
  Tui_markdown.sanitize text |> String.split_on_char '\n'
  |> List.map (fun text ->
       [ { Tui_markdown.text = text; style } ])

let content_style = function
  | Tui_state.User -> { Tui_markdown.default_style with tone = User }
  | Assistant -> { Tui_markdown.default_style with tone = Assistant }
  | Tool_result -> { Tui_markdown.default_style with tone = Tool }
  | Thinking -> { Tui_markdown.default_style with tone = Thinking }
  | Error -> { Tui_markdown.default_style with tone = Error }
  | Notice | Session_notice -> { Tui_markdown.default_style with tone = Tool }

let header (kind : Tui_state.entry_kind) =
  match kind with
  | Thinking ->
    Some ("thinking: ", { Tui_markdown.default_style with tone = Thinking })
  | Error ->
    Some ("error: ", { Tui_markdown.default_style with bold = true; tone = Error })
  | User | Assistant | Tool_result | Notice | Session_notice -> None

let transcript_entries_lines ?now state ~width =
  let width = max 1 width in
  let now = Option.value now ~default:(Unix.gettimeofday ()) in
  let entries =
    Tui_state.visible_entries state
    |> List.filter (fun entry ->
         match entry.Tui_state.kind with
         | Tui_state.Thinking | Tui_state.Error -> true
         | _ -> String.trim entry.Tui_state.text <> "")
  in
  let entry_lines entry =
    match entry.Tui_state.kind with
    | Tui_state.Tool_result when entry.Tui_state.streaming ->
      let elapsed =
        match entry.Tui_state.started_at with
        | Some started_at ->
            " (" ^ format_elapsed (now -. started_at) ^ ")"
        | None -> ""
      in
      [ [ span ~style:(content_style entry.kind)
            ("> " ^ entry.Tui_state.text ^ elapsed) ] ]
    | _ ->
      let header_lines =
        match header entry.Tui_state.kind with
        | None -> []
        | Some (text, style) -> [ [ span ~style text ] ]
      in
      let content_lines =
        match entry.Tui_state.kind with
        | Tool_result ->
          Tui_markdown.render_code_block (content_style entry.kind)
            entry.Tui_state.text
        | Tui_state.Assistant | Tui_state.Thinking
          when entry.Tui_state.streaming ->
          plain_content_lines (content_style entry.kind) entry.Tui_state.text
        | _ ->
          Tui_markdown.render_with_style ~width (content_style entry.kind)
            entry.Tui_state.text
      in
      header_lines @ content_lines
  in
  let rec join = function
    | [] -> []
    | [ entry ] -> entry_lines entry
    | entry :: (next :: _ as rest) ->
      let separator =
        if entry.Tui_state.kind = Tui_state.Tool_result
           && next.Tui_state.kind = Tui_state.Tool_result
        then []
        else [ [] ]
      in
      entry_lines entry @ separator @ join rest
  in
  let empty =
    if entries = [] then
      [ [ span "No messages yet. Type a prompt and press Enter; /help lists commands." ] ]
    else []
  in
  (empty @ join entries) |> Tui_markdown.wrap_lines ~width

let spinner_lines state ~width marker =
  let width = max 1 width in
  if not state.Tui_state.active then []
  else
    [ [ span ~style:{ Tui_markdown.default_style with bold = true; tone = Assistant }
          (marker ^ " streaming");
        span "  Enter: steer  Ctrl-F: follow up" ] ]
    |> Tui_markdown.wrap_lines ~width

type transcript_cache =
  | Empty
  | Cached of {
      session_id : string;
      revision : int;
      width : int;
      show_thinking : bool;
      lines : Tui_markdown.line list;
    }

let transcript_cache_empty () = Empty

let has_live_tool_elapsed state =
  List.exists
    (fun entry ->
      entry.Tui_state.kind = Tui_state.Tool_result
      && entry.Tui_state.streaming && entry.Tui_state.started_at <> None)
    (Tui_state.entries state)

let transcript_lines_cached ~cache ?spinner ?now state ~width =
  let width = max 1 width in
  let base_lines, cache =
    if has_live_tool_elapsed state then
      transcript_entries_lines ?now state ~width, cache
    else
      match cache with
      | Cached cached
        when cached.session_id = state.Tui_state.session_id
             && cached.revision = state.Tui_state.revision
             && cached.width = width
             && cached.show_thinking = state.Tui_state.show_thinking ->
          cached.lines, cache
      | _ ->
          let lines = transcript_entries_lines ?now state ~width in
          lines,
          Cached
            { session_id = state.Tui_state.session_id;
              revision = state.Tui_state.revision; width;
              show_thinking = state.Tui_state.show_thinking; lines }
  in
  let lines =
    match spinner with
    | Some marker -> base_lines @ spinner_lines state ~width marker
    | None -> base_lines
  in
  lines, cache

let transcript_lines ?spinner ?now state ~width =
  let lines, _ =
    transcript_lines_cached ~cache:(transcript_cache_empty ()) ?spinner ?now state
      ~width
  in
  lines

let optional number = match number with Some value -> string_of_int value | None -> "?"

let format_token_count = function
  | None -> "?"
  | Some value when value < 1000 && value > -1000 -> string_of_int value
  | Some value ->
    let sign, magnitude = if value < 0 then "-", -value else "", value in
    if magnitude >= 1_000_000 then
      let tenths = (magnitude + 50_000) / 100_000 in
      let whole = tenths / 10 in
      let fraction = tenths mod 10 in
      if fraction = 0 then Printf.sprintf "%s%dM" sign whole
      else Printf.sprintf "%s%d.%dM" sign whole fraction
    else
      let tenths = (magnitude + 50) / 100 in
      let whole = tenths / 10 in
      let fraction = tenths mod 10 in
      if fraction = 0 then Printf.sprintf "%s%dK" sign whole
      else Printf.sprintf "%s%d.%dK" sign whole fraction

let project_path state =
  match state.Tui_state.project_dir with
  | None -> "-"
  | Some path ->
    let path =
      match Sys.getenv_opt "HOME" with
      | Some home when home <> "" && path = home -> "~"
      | Some home when home <> ""
                    && String.starts_with ~prefix:(home ^ "/") path ->
        "~" ^ String.sub path (String.length home) (String.length path - String.length home)
      | _ -> path
    in
    let clipped =
      if String.length path > 25 then
        "..." ^ String.sub path (String.length path - 22) 22
      else path
    in
    match state.Tui_state.git_branch with
    | Some branch when branch <> "" -> clipped ^ "@" ^ branch
    | _ -> clipped

let profile state = Option.value state.Tui_state.profile ~default:"-"

let context_text state =
  match state.Tui_state.context_tokens, state.context_window with
  | Some tokens, Some window ->
    let percent = (tokens * 100 + window / 2) / window in
    Printf.sprintf "%d%%/%s" percent (format_token_count (Some window))
  | Some tokens, None -> format_token_count (Some tokens)
  | None, Some window -> "?%/" ^ format_token_count (Some window)
  | None, None -> optional state.context_messages

let cache_hit_text state =
  match state.Tui_state.cache_hit_rate with
  | Some rate -> Printf.sprintf "%.0f%%" (rate *. 100.0)
  | None -> "n/a"

let cost_text state =
  match state.Tui_state.cost with
  | Some amount -> Printf.sprintf "$%.2f" amount
  | None -> "unknown"

(* U+2500 BOX DRAWINGS LIGHT HORIZONTAL. *)
let horizontal_rule = "\xE2\x94\x80"

let divider width =
  let text =
    String.concat "" (List.init (max 1 width) (fun _ -> horizontal_rule))
  in
  [ span ~style:{ Tui_markdown.default_style with tone = Tool } text ]

let footer_lines ?(separator=false) state ~image_count ~width =
  let width = max 1 width in
  let queue =
    match state.Tui_state.pending_total with
    | Some total -> total
    | None -> state.pending_steer + state.pending_follow_up + state.pending_clear
  in
  let first_full =
    [ span ~style:{ Tui_markdown.default_style with bold = true } state.session_id;
      span "  ";
      span (project_path state);
      span "  ";
      span (profile state);
      span " • ";
      span state.model;
      span " • ";
      span (state.thinking ^ (if state.show_thinking then " (show)" else " (hide)")) ]
  in
  let second_full =
    [ span "↑";
      span (format_token_count state.prompt_tokens);
      span "  ↓";
      span (format_token_count state.completion_tokens);
      span "  ";
      span (context_text state);
      span "  CH:";
      span (cache_hit_text state);
      span "  cost:";
      span (cost_text state);
      span "  pending:";
      span (string_of_int queue);
      span "  images:";
      span (string_of_int image_count);
      span "  subagents:";
      span (string_of_int state.Tui_state.active_subagents);
      span "  todo:";
      span (string_of_int state.Tui_state.todo_count) ]
  in
  let first, second =
    if width < 40 then
      ( [ span ~style:{ Tui_markdown.default_style with bold = true } state.session_id;
          span "  ";
          span (project_path state) ],
        [ span "q:";
          span (string_of_int queue);
          span "  i:";
          span (string_of_int image_count) ]
        @ (if state.Tui_state.active_subagents > 0 then
             [ span "  a:";
               span (string_of_int state.Tui_state.active_subagents) ]
           else [])
        @ [ span "  todo:";
            span (string_of_int state.Tui_state.todo_count);
            span "  ";
            span (context_text state) ] )
    else if width < 100 then
      ( [ span ~style:{ Tui_markdown.default_style with bold = true } state.session_id;
          span "  ";
          span (project_path state);
          span "  ";
          span (profile state);
          span " • ";
          span state.model ],
        [ span "↑";
          span (format_token_count state.prompt_tokens);
          span "  ↓";
          span (format_token_count state.completion_tokens);
          span "  ";
          span (context_text state);
          span "  CH:";
          span (cache_hit_text state);
          span "  pending:";
          span (string_of_int queue);
          span "  images:";
          span (string_of_int image_count);
          span "  subagents:";
          span (string_of_int state.Tui_state.active_subagents);
          span "  todo:";
          span (string_of_int state.Tui_state.todo_count) ] )
    else first_full, second_full
  in
  let fit line =
    match Tui_markdown.wrap ~width line with
    | [] -> []
    | first :: _ -> first
  in
  let status = List.map fit [ first; second ] in
  if separator then divider width :: status else status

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

let viewport ?indicator ~top ~height lines =
  let height = max 0 height in
  let indicator =
    match indicator with Some text when text <> "" -> Some text | _ -> None
  in
  let reserved = if indicator <> None && height > 0 then 1 else 0 in
  let content_height = height - reserved in
  let visible = take_lines content_height (drop_lines top lines) in
  let padding = List.init (content_height - List.length visible) (fun _ -> []) in
  let lines = visible @ padding in
  match indicator with
  | None -> lines
  | Some text ->
    if reserved = 0 then lines
    else lines @ [ [ span ~style:{ Tui_markdown.default_style with tone = Tool } text ] ]

let scroll_offset ~total_lines ~height ~offset =
  let maximum = max 0 (total_lines - max 0 height) in
  max 0 (min maximum offset)

type viewport_plan = {
  offset : int;
  top : int;
  content_height : int;
  indicator : string option;
}

let plan_viewport ~total_lines ~height ~offset ~indicator =
  let total_lines = max 0 total_lines in
  let height = max 0 height in
  let requested_offset = max 0 offset in
  let initial_offset =
    scroll_offset ~total_lines ~height ~offset:requested_offset
  in
  let requested_indicator =
    match indicator with Some text when text <> "" -> Some text | _ -> None
  in
  let indicator =
    if requested_indicator <> None && initial_offset > 0 && height > 0 then
      requested_indicator
    else None
  in
  let content_height = height - if indicator <> None then 1 else 0 in
  let offset =
    scroll_offset ~total_lines ~height:content_height ~offset:requested_offset
  in
  let indicator = if offset > 0 && height > 0 then indicator else None in
  let content_height = height - if indicator <> None then 1 else 0 in
  let top = max 0 (total_lines - content_height - offset) in
  { offset; top; content_height; indicator }

let wrap_editor_source source ~width =
  List.map
    (fun line ->
      Tui_markdown.wrap ~width [ span line ] |> Tui_markdown.lines_text)
    source

let editor_line_count ?(wrap=true) editor ~width =
  let width = max 1 width in
  if wrap then
    wrap_editor_source (Tui_editor.lines editor) ~width
    |> List.fold_left (fun total line -> total + List.length line) 0
  else List.length (Tui_editor.lines editor)

let editor_input_height ?(wrap=true) editor ~width ~height =
  let line_count = editor_line_count ~wrap editor ~width in
  let content_cap = if wrap then 8 else 2 in
  if height >= 3 then max 2 (min (content_cap + 1) (line_count + 1))
  else height

let editor_glyphs text =
  try Zed_string.explode (Zed_string.of_utf8 (Tui_markdown.sanitize text))
  with _ -> []

let wrapped_cursor ~width ~row_count line cursor_column =
  let width = max 1 width in
  let rec normalize row column =
    if column >= width && row + 1 < row_count then normalize (row + 1) 0
    else row, max 0 (min (width - 1) column)
  in
  let rec loop row column index = function
    | [] -> normalize row column
    | glyph :: rest ->
      let glyph_width = max 0 (Zed_char.width glyph) in
      let display_width = if glyph_width > width then 1 else glyph_width in
      let row, column =
        if column > 0 && column + display_width > width then row + 1, 0
        else row, column
      in
      if cursor_column <= index then normalize row column
      else loop row (column + display_width) (index + 1) rest
  in
  loop 0 0 0 (editor_glyphs line)

let editor_lines ?(framed=false) ?(wrap=true) editor ~width ~height =
  let width = max 1 width in
  let height = max 1 height in
  let framed = framed && height > 1 in
  let content_height = if framed then height - 1 else height in
  let source = Tui_editor.lines editor in
  let cursor_line, cursor_column = Tui_editor.cursor_coordinates editor in
  let cursor_line = max 0 (min (List.length source - 1) cursor_line) in
  let cursor_column = max 0 cursor_column in
  let cursor_character_column =
    max 0 (Tui_editor.cursor_character_column editor)
  in
  let finish lines cursor =
    let padding = List.init (content_height - List.length lines) (fun _ -> []) in
    let lines = lines @ padding in
    let lines = if framed then divider width :: lines else lines in
    let cursor = Option.map (fun (x, y) -> x, y + if framed then 1 else 0) cursor in
    lines, cursor
  in
  if wrap then (
    let wrapped = wrap_editor_source source ~width in
    let rows = List.concat wrapped in
    let preceding_rows =
      take_lines cursor_line wrapped
      |> List.fold_left (fun total line -> total + List.length line) 0
    in
    let current = List.nth wrapped cursor_line in
    let local_row, local_column =
      wrapped_cursor ~width ~row_count:(List.length current)
        (List.nth source cursor_line) cursor_character_column
    in
    let cursor_row = preceding_rows + local_row in
    let top =
      if cursor_row < content_height then 0 else cursor_row - content_height + 1
    in
    let visible = take_lines content_height (drop_lines top rows) in
    let lines = List.map (fun text -> [ span text ]) visible in
    let cursor =
      if cursor_row >= top && cursor_row < top + content_height then
        Some (local_column, cursor_row - top)
      else None
    in
    finish lines cursor)
  else
    let top =
      if cursor_line < content_height then 0 else cursor_line - content_height + 1
    in
    let visible = take_lines content_height (drop_lines top source) in
    let rec build source_index row acc cursor = function
      | [] -> List.rev acc, cursor
      | line :: rest ->
        let available = max 1 width in
        let offset =
          if source_index = cursor_line then max 0 (cursor_column - available + 1)
          else 0
        in
        let clipped = Tui_markdown.clip ~offset ~width:available line in
        let output = [ span clipped ] in
        let cursor =
          if source_index = cursor_line then
            Some (max 0 (min (width - 1) (cursor_column - offset)), row)
          else cursor
        in
        build (source_index + 1) (row + 1) (output :: acc) cursor rest
    in
    let lines, cursor = build top 0 [] None visible in
    finish lines cursor

let selector_lines selector ~current_id ~width =
  let width = max 1 width in
  let truncate limit text =
    let limit = max 0 limit in
    if Tui_markdown.display_width text <= limit then text
    else if limit <= 3 then Tui_markdown.clip ~offset:0 ~width:limit text
    else Tui_markdown.clip ~offset:0 ~width:(limit - 3) text ^ "..."
  in
  let title_text =
    truncate width
      "resume session (Up/Down or j/k, PageUp/PageDown, Right expand, Left collapse, Enter, Esc):"
  in
  let title =
    [ span ~style:{ Tui_markdown.default_style with bold = true } title_text ]
  in
  let rows = Tui_sessions.visible selector in
  let selected_index = selector.Tui_sessions.selected - selector.Tui_sessions.top in
  let max_id_width =
    List.fold_left
      (fun maximum row ->
        match row.Tui_sessions.kind with
        | Tui_sessions.Entry info ->
          max maximum (Tui_markdown.display_width info.Tui_sessions.id)
        | Tui_sessions.Unparented_group _ -> maximum)
      0 rows
  in
  let available = max 0 (width - 5) in
  let id_column =
    if available = 0 then 0
    else min max_id_width (max 1 (available / 3))
  in
  let rows =
    List.mapi
      (fun index row ->
        let marker =
          match row.Tui_sessions.kind with
          | Tui_sessions.Entry info when info.Tui_sessions.id = current_id -> "*"
          | _ -> " "
        in
        let selected = if index = selected_index then "> " else "  " in
        let depth_spaces = String.make (2 * row.Tui_sessions.depth) ' ' in
        let tree_marker =
          if row.Tui_sessions.child_count = 0 then "  "
          else if row.Tui_sessions.expanded then "- "
          else "+ "
        in
        let prefix = marker ^ selected ^ depth_spaces ^ tree_marker in
        let id_text, name_text, readable =
          match row.Tui_sessions.kind with
          | Tui_sessions.Entry info ->
            let name_text =
              match info.Tui_sessions.name with
              | Some name when name <> "" -> name
              | _ ->
                if info.Tui_sessions.readable then ""
                else "unreadable: " ^ info.Tui_sessions.detail
            in
            let name_text =
              if info.Tui_sessions.subagent <> None then "sub: " ^ name_text
              else name_text
            in
            (truncate id_column info.Tui_sessions.id, name_text,
             info.Tui_sessions.readable)
          | Tui_sessions.Unparented_group _ ->
            (String.make id_column ' ', "unparented subagents", true)
        in
        let suffix =
          if row.Tui_sessions.child_count > 0 then
            Printf.sprintf " [%d sub]" row.Tui_sessions.child_count
          else ""
        in
        let id_padding =
          String.make
            (max 0 (id_column - Tui_markdown.display_width id_text)) ' '
        in
        let reserved =
          Tui_markdown.display_width prefix + id_column + 2
          + Tui_markdown.display_width suffix
        in
        let name_width = max 0 (width - reserved) in
        let text =
          prefix ^ id_text ^ id_padding ^ "  "
          ^ truncate name_width name_text ^ suffix
        in
        let text = truncate width text in
        let style =
          if readable then Tui_markdown.default_style
          else { Tui_markdown.default_style with tone = Error }
        in
        [ span ~style text ])
      rows
  in
  title :: rows

let attribute ?(color=true) ?(theme=Terminal_style.default_theme) style =
  if not color then Notty.A.empty
  else
    let open Notty.A in
    let color =
      match theme, style.Tui_markdown.tone with
      | Terminal_style.Dark, Default -> empty
      | Dark, Heading -> fg lightcyan
      | Dark, Quote -> fg lightblack
      | Dark, Link -> fg lightblue
      | Dark, Error -> fg lightred
      | Dark, Tool -> fg cyan
      | Dark, Thinking -> fg lightmagenta
      | Dark, User -> fg lightgreen
      | Dark, Assistant -> fg lightwhite
      | Dark, Math -> fg lightmagenta
      | Light, Default -> empty
      | Light, Heading -> fg blue
      | Light, Quote -> fg black
      | Light, Link -> fg blue
      | Light, Error -> fg red
      | Light, Tool -> fg cyan
      | Light, Thinking -> fg magenta
      | Light, User -> fg blue
      | Light, Assistant -> empty
      | Light, Math -> fg magenta
    in
    let color =
      if style.code then
        match theme with
        | Terminal_style.Dark -> fg yellow
        | Light -> fg magenta
      else color
    in
    let color = if style.bold then st bold ++ color else color in
    if style.italic then st italic ++ color else color

let line_image ?(color=true) ?(theme=Terminal_style.default_theme) ~width line =
  let width = max 1 width in
  if line = [] then I.void width 1
  else
    List.map
      (fun (span : Tui_markdown.span) ->
        try I.string (attribute ~color ~theme span.style) (safe_text span.text)
        with _ -> I.string Notty.A.empty "[invalid text]")
      line
    |> I.hcat |> I.hsnap ~align:`Left width

let lines_image ?(color=true) ?(theme=Terminal_style.default_theme) ~width lines =
  List.map (line_image ~color ~theme ~width) lines |> I.vcat
