type tone =
  | Default
  | Heading
  | Quote
  | Link
  | Error
  | Tool
  | Thinking
  | User
  | Assistant
  | Math

type style = {
  bold : bool;
  italic : bool;
  code : bool;
  tone : tone;
}

type span = { text : string; style : style }
type line = span list

let default_style = { bold = false; italic = false; code = false; tone = Default }

let encode_uchar uchar =
  Zed_char.to_utf8 (Zed_char.unsafe_of_uChar uchar)

let escape_control code =
  match code with
  | 9 -> "\\t"
  | 10 -> "\\n"
  | 13 -> "\\r"
  | _ -> Printf.sprintf "\\x%02X" code

let sanitize_bytes text =
  let buffer = Buffer.create (String.length text * 2) in
  String.iter
    (fun character ->
      let code = Char.code character in
      if code < 32 || code = 127 then Buffer.add_string buffer (escape_control code)
      else if code < 128 then Buffer.add_char buffer character
      else Buffer.add_string buffer (Printf.sprintf "\\x%02X" code))
    text;
  Buffer.contents buffer

let sanitize_line text =
  try
    let decoded = Zed_string.of_utf8 text in
    let buffer = Buffer.create (String.length text) in
    List.iter
      (fun uchar ->
        let code = Uchar.to_int uchar in
        if code < 32 || code = 127 || (code >= 128 && code <= 159) then
          Buffer.add_string buffer (escape_control code)
        else if code = 0x2028 || code = 0x2029 then
          Buffer.add_string buffer (Printf.sprintf "\\u%04X" code)
        else Buffer.add_string buffer (encode_uchar uchar))
      (Zed_string.to_raw_list decoded);
    Buffer.contents buffer
  with _ -> sanitize_bytes text

let sanitize text =
  String.split_on_char '\n' text |> List.map sanitize_line
  |> String.concat "\n"

let glyphs text =
  try Zed_string.explode (Zed_string.of_utf8 (sanitize_line text))
  with _ ->
    let fallback = sanitize_bytes text in
    (try Zed_string.explode (Zed_string.of_utf8 fallback) with _ -> [])

let display_width text =
  List.fold_left (fun total glyph -> total + max 0 (Zed_char.width glyph)) 0
    (glyphs text)

let clip ~offset ~width text =
  let offset = max 0 offset in
  let width = max 0 width in
  let rec skip remaining = function
    | [] -> []
    | glyph :: rest ->
      let glyph_width = max 0 (Zed_char.width glyph) in
      if glyph_width <= remaining then skip (remaining - glyph_width) rest
      else glyph :: rest
  in
  let rec take remaining acc = function
    | [] -> List.rev acc
    | glyph :: rest ->
      let glyph_width = max 0 (Zed_char.width glyph) in
      if glyph_width <= remaining then
        take (remaining - glyph_width) (Zed_char.to_utf8 glyph :: acc) rest
      else if glyph_width > 0 && remaining = 1 then List.rev (" " :: acc)
      else List.rev acc
  in
  take width [] (skip offset (glyphs text)) |> String.concat ""

let find_char text character start =
  let rec loop index =
    if index >= String.length text then None
    else if text.[index] = character then Some index
    else loop (index + 1)
  in
  loop start

let backtick_run text index =
  let rec count position =
    if position < String.length text && text.[position] = '`' then
      count (position + 1)
    else position
  in
  count index - index

let find_backtick_run text start run =
  let rec loop position =
    if position >= String.length text || text.[position] = '\n' then None
    else if text.[position] <> '`' then loop (position + 1)
    else
      let actual = backtick_run text position in
      if actual = run then Some position else loop (position + actual)
  in
  loop start

let find_sub text needle start =
  let needle_length = String.length needle in
  let text_length = String.length text in
  let rec loop index =
    if index + needle_length > text_length then None
    else if String.sub text index needle_length = needle then Some index
    else loop (index + 1)
  in
  if needle_length = 0 then Some start else loop start

let add_span spans text style =
  if text <> "" then spans := { text; style } :: !spans

let add_parsed spans parsed = spans := List.rev_append parsed !spans

let uchar_at text index =
  if index < 0 || index >= String.length text then None
  else
    let decoded = String.get_utf_8_uchar text index in
    if Uchar.utf_decode_is_valid decoded then
      Some (Uchar.utf_decode_uchar decoded)
    else None

let uchar_before text index =
  if index <= 0 then None
  else
    let rec start position =
      if position <= 0 then 0
      else if Char.code text.[position - 1] land 0xC0 = 0x80 then
        start (position - 1)
      else position - 1
    in
    uchar_at text (start index)

let is_word_uchar uchar =
  match Uucp.Gc.general_category uchar with
  | `Ll | `Lm | `Lo | `Lt | `Lu | `Mc | `Me | `Mn | `Nd | `Nl | `No ->
    true
  | _ -> false

let underscore_opens text index run =
  let before_ok =
    match uchar_before text index with
    | None -> true
    | Some uchar -> not (is_word_uchar uchar)
  in
  let after = index + run in
  let after_ok =
    match uchar_at text after with
    | None -> false
    | Some uchar -> not (Uucp.White.is_white_space uchar)
  in
  before_ok && after_ok

let underscore_closes text index run =
  let before_ok =
    match uchar_before text index with
    | None -> false
    | Some uchar -> not (Uucp.White.is_white_space uchar)
  in
  let after = index + run in
  let after_ok =
    match uchar_at text after with
    | None -> true
    | Some uchar -> not (is_word_uchar uchar)
  in
  before_ok && after_ok

let underscore_run_length text index =
  let rec count position =
    if position < String.length text && text.[position] = '_' then
      count (position + 1)
    else position - index
  in
  count index

let find_closing_delimiter marker delimiter text content_start =
  if marker <> '_' then find_sub text delimiter content_start
  else
    let run = String.length delimiter in
    let rec loop index =
      if index >= String.length text then None
      else if text.[index] <> '_' then loop (index + 1)
      else
        let actual = underscore_run_length text index in
        if actual = run && index > content_start
           && underscore_closes text index run
        then Some index
        else loop (index + actual)
    in
    loop content_start

let escapable character =
  match character with
  | '!' | '"' | '#' | '$' | '%' | '&' | '\'' | '(' | ')' | '*' | '+'
  | ',' | '-' | '.' | '/' | ':' | ';' | '<' | '=' | '>' | '?' | '@'
  | '[' | '\\' | ']' | '^' | '_' | '`' | '{' | '|' | '}' | '~' -> true
  | _ -> false

let rec parse_inline depth style text =
  if depth > 16 then [ { text; style } ]
  else
    let length = String.length text in
    let buffer = Buffer.create length in
    let spans = ref [] in
    let flush () =
      if Buffer.length buffer > 0 then (
        add_span spans (Buffer.contents buffer) style;
        Buffer.clear buffer)
    in
    let rec loop index =
      if index >= length then flush ()
      else
        match Tui_latex.segment_at text index with
        | Some (Tui_latex.Math math, consumed) ->
          flush ();
          let rendered =
            if math.display then String.map (fun c -> if c = '\n' then ' ' else c) math.rendered
            else math.rendered
          in
          add_span spans rendered { style with tone = Math };
          loop (index + consumed)
        | Some (Tui_latex.Text source, consumed) ->
          flush ();
          add_span spans source style;
          loop (index + consumed)
        | None ->
          match text.[index] with
        | '\\' when index + 1 < length && escapable text.[index + 1] ->
          flush ();
          Buffer.add_char buffer text.[index + 1];
          loop (index + 2)
        | '\\' ->
          Buffer.add_char buffer '\\';
          loop (index + 1)
        | '`' ->
          flush ();
          let run = backtick_run text index in
          (match find_backtick_run text (index + run) run with
           | Some ending when ending > index + run ->
             let code_style = { style with code = true } in
             add_span spans
               (String.sub text (index + run) (ending - index - run)) code_style;
             loop (ending + run)
           | _ ->
             Buffer.add_string buffer (String.make run '`');
             loop (index + run))
        | ('*' | '_') as marker ->
          flush ();
          let delimiter = String.make 1 marker in
          let double = index + 1 < length && text.[index + 1] = marker in
          let delimiter =
            if double then String.make 2 marker else delimiter
          in
          let content_start = index + String.length delimiter in
          let opens =
            marker <> '_'
            || underscore_opens text index (String.length delimiter)
          in
          if not opens then (
            Buffer.add_string buffer delimiter;
            loop content_start)
          else
            (match
               find_closing_delimiter marker delimiter text content_start
             with
             | Some ending when ending > content_start ->
               let content =
                 String.sub text content_start (ending - content_start)
               in
               let nested =
                 if double then { style with bold = true }
                 else { style with italic = true }
               in
               add_parsed spans (parse_inline (depth + 1) nested content);
               loop (ending + String.length delimiter)
             | _ ->
               Buffer.add_string buffer delimiter;
               loop content_start)
        | '[' ->
          flush ();
          (match find_sub text "](" (index + 1) with
           | Some label_end -> (
             match find_char text ')' (label_end + 2) with
             | Some target_end ->
               let label =
                 String.sub text (index + 1) (label_end - index - 1)
               in
               let target =
                 String.sub text (label_end + 2) (target_end - label_end - 2)
               in
               let link_style = { style with tone = Link } in
               add_parsed spans (parse_inline (depth + 1) link_style label);
               add_span spans (" <" ^ target ^ ">") link_style;
               loop (target_end + 1)
             | None ->
               Buffer.add_char buffer '[';
               loop (index + 1))
           | None ->
             Buffer.add_char buffer '[';
             loop (index + 1))
        | '<' ->
          flush ();
          (match find_char text '>' (index + 1) with
           | Some ending ->
             let target = String.sub text (index + 1) (ending - index - 1) in
             if String.starts_with ~prefix:"http://" target
                || String.starts_with ~prefix:"https://" target
                || String.starts_with ~prefix:"mailto:" target
             then (
               add_span spans ("<" ^ target ^ ">") { style with tone = Link };
               loop (ending + 1))
             else (
               Buffer.add_char buffer '<';
               loop (index + 1))
           | None ->
             Buffer.add_char buffer '<';
             loop (index + 1))
        | character ->
          Buffer.add_char buffer character;
          loop (index + 1)
    in
    loop 0;
    List.rev !spans

let fence line =
  let trimmed = String.trim line in
  let length = String.length trimmed in
  if length >= 3 && (trimmed.[0] = '`' || trimmed.[0] = '~') then
    let marker = trimmed.[0] in
    let rec count index =
      if index < length && trimmed.[index] = marker then count (index + 1)
      else index
    in
    let count = count 0 in
    if count >= 3 then Some (marker, count) else None
  else None

let closing_fence (marker, minimum) line =
  match fence line with
  | Some (found_marker, count) ->
    found_marker = marker && count >= minimum
    && String.trim line |> String.for_all (fun character -> character = marker)
  | None -> false

let heading line =
  let trimmed = String.trim line in
  let length = String.length trimmed in
  let rec count index =
    if index < length && trimmed.[index] = '#' then count (index + 1) else index
  in
  let count = count 0 in
  if count > 0 && count <= 6 && count < length && trimmed.[count] = ' ' then
    Some (count, String.sub trimmed (count + 1) (length - count - 1))
  else None

let quote line =
  let length = String.length line in
  let rec skip index =
    if index < length && (line.[index] = ' ' || line.[index] = '\t') then
      skip (index + 1)
    else index
  in
  let start = skip 0 in
  if start < length && line.[start] = '>' then
    let content_start =
      if start + 1 < length && line.[start + 1] = ' ' then start + 2
      else start + 1
    in
    Some (String.sub line 0 content_start,
          String.sub line content_start (length - content_start))
  else None

let list_item line =
  let length = String.length line in
  let rec spaces index =
    if index < length && line.[index] = ' ' then spaces (index + 1) else index
  in
  let start = spaces 0 in
  if start + 1 < length
     && (line.[start] = '-' || line.[start] = '*' || line.[start] = '+')
     && line.[start + 1] = ' '
  then Some (start + 2)
  else
    let rec digits index =
      if index < length && line.[index] >= '0' && line.[index] <= '9' then
        digits (index + 1)
      else index
    in
    let ending = digits start in
    if ending > start && ending + 1 < length && line.[ending] = '.'
       && line.[ending + 1] = ' '
    then Some (ending + 2)
    else None

let render_line style line =
  match heading line with
  | Some (level, content) ->
    let prefix = { text = String.make level '#' ^ " "; style = { style with bold = true; tone = Heading } } in
    [ prefix :: parse_inline 0 { style with bold = true; tone = Heading } content ]
  | None -> (
    match quote line with
    | Some (prefix, content) ->
      let quoted = parse_inline 0 { style with tone = Quote } content in
      [ { text = prefix; style = { style with tone = Quote } } :: quoted ]
    | None -> (
      match list_item line with
      | Some content_start ->
        let prefix = String.sub line 0 content_start in
        let content =
          String.sub line content_start (String.length line - content_start)
        in
        [ { text = prefix; style } :: parse_inline 0 style content ]
      | None -> [ parse_inline 0 style line ]))

let rec collect_fence style (marker, minimum) lines acc =
  match lines with
  | [] -> List.rev acc, []
  | line :: rest when closing_fence (marker, minimum) line ->
    List.rev acc, rest
  | line :: rest ->
    let code_style = { style with code = true } in
    let code_line =
      [ { text = "  "; style = code_style }; { text = line; style = code_style } ]
    in
    collect_fence style (marker, minimum) rest (code_line :: acc)

let render_blocks style text =
  let rec blocks acc = function
    | [] -> List.rev acc
    | line :: rest -> (
      match fence line with
      | Some marker ->
        let code, remaining = collect_fence style marker rest [] in
        blocks (List.rev_append code acc) remaining
      | None -> blocks (List.rev_append (render_line style line) acc) rest)
  in
  blocks [] (String.split_on_char '\n' text)

let display_lines style rendered =
  let style = { style with tone = Math } in
  String.split_on_char '\n' rendered
  |> List.map (fun text ->
       [ { text = "  "; style }; { text; style } ])

let separate acc =
  match List.rev acc with
  | [] -> acc
  | last :: _ when last = [] -> acc
  | _ -> acc @ [ [] ]

let render_with_style style text =
  let sanitized = sanitize text in
  let segments = Tui_latex.segments sanitized in
  let has_display =
    List.exists
      (function Tui_latex.Math math -> math.display | Tui_latex.Text _ -> false)
      segments
  in
  if not has_display then render_blocks style sanitized
  else
    let rec loop segments acc buffer after_display =
      match segments with
      | [] ->
        let remaining =
          if Buffer.length buffer = 0 then []
          else render_blocks style (Buffer.contents buffer)
        in
        let acc =
          if after_display && remaining <> []
             && (match remaining with first :: _ -> first <> [] | [] -> false)
          then separate acc
          else acc
        in
        acc @ remaining
      | Tui_latex.Text source :: rest ->
        Buffer.add_string buffer source;
        loop rest acc buffer after_display
      | Tui_latex.Math math :: rest when not math.display ->
        Buffer.add_string buffer math.source;
        loop rest acc buffer after_display
      | Tui_latex.Math math :: rest ->
        let before =
          if Buffer.length buffer = 0 then []
          else render_blocks style (Buffer.contents buffer)
        in
        Buffer.clear buffer;
        let acc = acc @ before in
        let acc = if acc = [] then acc else separate acc in
        loop rest (acc @ display_lines style math.rendered) buffer true
    in
    loop segments [] (Buffer.create (String.length sanitized)) false

let render text = render_with_style default_style text

let render_code_block style text =
  let code_style = { style with code = true } in
  sanitize text |> String.split_on_char '\n'
  |> List.map (fun line ->
       [ { text = "  "; style = code_style };
         { text = line; style = code_style } ])

let plain line =
  List.fold_left (fun text span -> text ^ span.text) "" line

let lines_text lines = List.map plain lines

type cell = { glyph : Zed_char.t; style : style }

let cells_to_line cells =
  let buffer_for cell =
    let buffer = Buffer.create 32 in
    Buffer.add_string buffer (Zed_char.to_utf8 cell.glyph);
    cell.style, buffer
  in
  let finish current acc =
    match current with
    | None -> acc
    | Some (style, buffer) ->
      { text = Buffer.contents buffer; style } :: acc
  in
  let rec group current acc = function
    | [] -> List.rev (finish current acc)
    | cell :: rest -> (
      match current with
      | None -> group (Some (buffer_for cell)) acc rest
      | Some (style, buffer) when style = cell.style ->
        Buffer.add_string buffer (Zed_char.to_utf8 cell.glyph);
        group current acc rest
      | Some _ ->
        let acc = finish current acc in
        group (Some (buffer_for cell)) acc rest)
  in
  group None [] cells

let wrap_one width line =
  let width = max 1 width in
  let rec wrap_cells cells current current_width acc =
    match cells with
    | [] ->
      let acc =
        if current = [] then acc else cells_to_line (List.rev current) :: acc
      in
      List.rev acc
    | cell :: rest ->
      let cell_width = max 0 (Zed_char.width cell.glyph) in
      let cell, cell_width =
        if cell_width > width then
          ({ cell with glyph = Zed_char.unsafe_of_uChar (Uchar.of_char ' ') }, 1)
        else cell, cell_width
      in
      if current <> [] && current_width + cell_width > width then (
        let acc = cells_to_line (List.rev current) :: acc in
        wrap_cells rest [ cell ] cell_width acc)
      else wrap_cells rest (cell :: current) (current_width + cell_width) acc
  in
  let cells =
    List.concat_map
      (fun (span : span) ->
        List.map (fun glyph -> { glyph; style = span.style }) (glyphs span.text))
      line
  in
  if cells = [] then [ [] ] else wrap_cells cells [] 0 []

let wrap ~width line = wrap_one width line

let wrap_lines ~width lines = List.concat_map (wrap ~width) lines
