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

(* Rendering context threaded through the cmarkit walk. *)
type render_ctx = {
  base : style;
  defs : Cmarkit.Label.defs;
  width : int option;
}

let math_source_lines display math =
  let lines =
    List.map
      (fun (blanks, line) ->
        blanks ^ Cmarkit.Block_line.to_string line)
      (Cmarkit.Inline.Math_span.tex_layout math)
  in
  let delimiter = if display then "$$" else "$" in
  let rec suffix_last = function
    | [] -> []
    | [ line ] -> [ line ^ delimiter ]
    | line :: rest -> line :: suffix_last rest
  in
  match lines with
  | [] -> [ delimiter ^ delimiter ]
  | [ line ] -> [ delimiter ^ line ^ delimiter ]
  | first :: rest -> (delimiter ^ first) :: suffix_last rest

let render_display_lines_opt style tex =
  match Tui_latex.render_display_opt tex with
  | None -> None
  | Some rendered ->
    Some
      (if rendered = "" then []
       else
         String.split_on_char '\n' rendered
         |> List.map (fun text ->
              [ { text = "  "; style }; { text; style } ]))

let render_inline_math_opt tex =
  match Tui_latex.render_inline_opt tex with
  | None -> None
  | Some rendered ->
    Some (String.map (fun c -> if c = '\n' then ' ' else c) rendered)

let math_marker text =
  String.exists
    (fun c ->
      let code = Char.code c in
      code >= 128
      || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
      || c = '\\' || String.contains "+^<>=-/\\*()[]{}_|" c)
    text

let link_dest ctx link =
  let open Cmarkit in
  match Inline.Link.reference link with
  | `Inline (def, _) ->
    (match Link_definition.dest def with
     | Some (dest, _) -> Some dest
     | None -> None)
  | `Ref _ -> (
    match Inline.Link.reference_definition ctx.defs link with
    | Some (Cmarkit.Link_definition.Def (def, _)) -> (
      match Link_definition.dest def with
      | Some (dest, _) -> Some dest
      | None -> None)
    | _ -> None)

let is_footnote_reference ctx link =
  let open Cmarkit in
  match Inline.Link.reference link with
  | `Ref ((`Shortcut | `Collapsed), _, _) -> (
    match Inline.Link.reference_definition ctx.defs link with
    | Some (Cmarkit.Block.Footnote.Def _) -> true
    | _ -> false)
  | `Ref (`Full, _, _) | `Inline _ -> false

let footnote_label_text link =
  let open Cmarkit in
  match Inline.Link.reference link with
  | `Ref (_, _, defined) -> Label.text_to_string defined
  | `Inline _ -> ""

let footnote_reference_text link =
  let label = footnote_label_text link in
  if label = "" then "[^?]" else "[" ^ label ^ "]"

(* Inline rendering returning completed lines plus the line in progress.
   Display math and hard breaks complete the current line. *)
let render_inlines_lines ctx style (inline : Cmarkit.Inline.t) =
  let completed = ref [] in
  let current = ref [] in
  let flush () =
    if !current <> [] then
      completed := List.rev !current :: !completed;
    current := []
  in
  let push span = current := span :: !current in
  let append text st =
    if text <> "" then push { text = sanitize_line text; style = st }
  in
  let append_source st source =
    match String.split_on_char '\n' source with
    | [] -> ()
    | first :: rest ->
      append first st;
      List.iter
        (fun line ->
          flush ();
          if line = "" then completed := [] :: !completed
          else append line st)
        rest
  in
  let rec walk st = function
    | Cmarkit.Inline.Text (text, _) -> append text st
    | Cmarkit.Inline.Inlines (inlines, _) ->
      List.iter (walk st) inlines
    | Cmarkit.Inline.Emphasis (emphasis, _) ->
      walk { st with italic = true } (Cmarkit.Inline.Emphasis.inline emphasis)
    | Cmarkit.Inline.Strong_emphasis (emphasis, _) ->
      walk { st with bold = true } (Cmarkit.Inline.Emphasis.inline emphasis)
    | Cmarkit.Inline.Ext_strikethrough (strike, _) ->
      walk st (Cmarkit.Inline.Strikethrough.inline strike)
    | Cmarkit.Inline.Code_span (code_span, _) ->
      append (Cmarkit.Inline.Code_span.code code_span) { st with code = true }
    | Cmarkit.Inline.Autolink (autolink, _) ->
      append ("<" ^ fst (Cmarkit.Inline.Autolink.link autolink) ^ ">")
        { st with tone = Link }
    | Cmarkit.Inline.Link (link, _) ->
      if is_footnote_reference ctx link then
        append (footnote_reference_text link) st
      else
        let link_style = { st with tone = Link } in
        walk link_style (Cmarkit.Inline.Link.text link);
        (match link_dest ctx link with
         | Some dest -> append (" <" ^ dest ^ ">") link_style
         | None -> ())
    | Cmarkit.Inline.Image (link, _) ->
      let link_style = { st with tone = Link } in
      append "!" st;
      walk link_style (Cmarkit.Inline.Link.text link);
      (match link_dest ctx link with
       | Some dest -> append (" <" ^ dest ^ ">") link_style
       | None -> ())
    | Cmarkit.Inline.Break _ -> flush ()
    | Cmarkit.Inline.Raw_html (lines, _) ->
      let text =
        List.map Cmarkit.Block_line.tight_to_string lines
        |> String.concat " "
      in
      append text st
    | Cmarkit.Inline.Ext_math_span (math, _) ->
      let tex = Cmarkit.Inline.Math_span.tex math in
      let display = Cmarkit.Inline.Math_span.display math in
      let source = String.concat "\n" (math_source_lines display math) in
      if display then
        (match render_display_lines_opt { st with tone = Math } tex with
         | Some lines ->
           flush ();
           completed := List.rev lines @ !completed
         | None -> append_source st source)
      else if not (math_marker tex) then append_source st source
      else
        (match render_inline_math_opt tex with
         | Some rendered -> append rendered { st with tone = Math }
         | None -> append_source st source)
    | _ -> ()
  in
  walk style inline;
  flush ();
  match List.rev !completed with
  | [] -> [ [] ]
  | lines -> lines

let render_inlines_flat ctx style inline =
  let lines =
    render_inlines_lines ctx style inline
    |> List.filter (fun line -> line <> [])
  in
  let rec join = function
    | [] -> []
    | [ line ] -> line
    | line :: rest -> line @ [ { text = " "; style } ] @ join rest
  in
  join lines |> List.filter (fun span -> span.text <> "")

let prefix_line prefix style line =
  if prefix = "" then line else { text = prefix; style } :: line

(* Word-aware wrapping for table cells: whole words stay on one visual
   row; only words wider than the column fall back to character wrap. *)
let wrap_cell ~width (line : line) =
  let width = max 1 width in
  if display_width (List.fold_left (fun t span -> t ^ span.text) "" line) <= width
  then [ line ]
  else
    let words = ref [] in
    let current = ref [] in
    let flush_word () =
      if !current <> [] then (words := List.rev !current :: !words; current := [])
    in
    List.iter
      (fun (span : span) ->
        String.split_on_char ' ' span.text
        |> List.iteri (fun index part ->
             if index > 0 then flush_word ();
             if part <> "" then current := { text = part; style = span.style } :: !current))
      line;
    flush_word ();
    let words = List.rev !words in
    let word_width word =
      List.fold_left (fun t span -> t + display_width span.text) 0 word
    in
    let rec loop current current_width acc = function
      | [] -> List.rev (if current = [] then acc else current :: acc)
      | word :: rest ->
        let w = word_width word in
        if w > width then
          let chunks = wrap ~width word in
          let acc =
            List.rev (List.map (fun chunk -> [ chunk ]) chunks)
            @ (if current = [] then [] else [ current ]) @ acc
          in
          loop [] 0 acc rest
        else if current = [] then loop [ word ] w acc rest
        else if current_width + 1 + w > width then
          loop [ word ] w (current :: acc) rest
        else loop (current @ [ word ]) (current_width + 1 + w) acc rest
    in
    loop [] 0 [] words
    |> List.map (fun (row : span list list) ->
         List.mapi (fun index (word : span list) ->
           if index = 0 then word
           else
             match word with
             | [] -> []
             | first :: _ -> { text = " "; style = first.style } :: word)
         row
         |> List.concat)

let rec render_blocks_pc ctx ~first ~cont (blocks : Cmarkit.Block.t list) =
  let rec loop is_first acc = function
    | [] -> List.rev acc
    | block :: rest ->
      let lines =
        render_block_pc ctx ~first:(if is_first then first else cont) ~cont block
      in
      loop false (List.rev_append lines acc) rest
  in
  loop true [] blocks

and render_block_pc ctx ~first ~cont (block : Cmarkit.Block.t) =
  let open Cmarkit in
  let open Block in
  match block with
  | Block.Blank_line _ -> [ prefix_line cont ctx.base [] ]
  | Block.Blocks (blocks, _) -> render_blocks_pc ctx ~first ~cont blocks
  | Block.Paragraph (paragraph, _) ->
    render_inlines_lines ctx ctx.base (Paragraph.inline paragraph)
    |> List.mapi (fun index line ->
         prefix_line (if index = 0 then first else cont) ctx.base line)
  | Block.Heading (heading, _) ->
    let level = Heading.level heading in
    let head_style = { ctx.base with bold = true; tone = Heading } in
    let prefix = first ^ String.make level '#' ^ " " in
    render_inlines_lines ctx head_style (Heading.inline heading)
    |> List.mapi (fun index line ->
         if index = 0 then prefix_line prefix head_style line
         else prefix_line cont head_style line)
  | Block.Block_quote (quote, _) ->
    render_block_pc ctx ~first:(first ^ "> ") ~cont:(cont ^ "> ")
      (Block_quote.block quote)
  | Block.Code_block (code_block, _) ->
    let code_style = { ctx.base with code = true } in
    List.mapi
      (fun index line ->
        let text = Block_line.to_string line in
        prefix_line (if index = 0 then first else cont) code_style
          [ { text = "  "; style = code_style };
            { text; style = code_style } ])
      (Code_block.code code_block)
  | Block.Ext_math_block (code_block, _) ->
    let tex =
      List.map Block_line.to_string (Code_block.code code_block)
      |> String.concat "\n"
    in
    (match render_display_lines_opt { ctx.base with tone = Math } tex with
     | Some lines ->
       List.mapi
         (fun index line ->
           prefix_line (if index = 0 then first else cont) ctx.base line)
         lines
     | None ->
       let code_style = { ctx.base with code = true } in
       String.split_on_char '\n' tex
       |> List.mapi (fun index line ->
            prefix_line (if index = 0 then first else cont) code_style
              [ { text = "  "; style = code_style };
                { text = line; style = code_style } ]))
  | Block.Thematic_break _ -> [ prefix_line first ctx.base [ { text = "---"; style = ctx.base } ] ]
  | Block.Html_block (lines, _) ->
    List.mapi
      (fun index line ->
        prefix_line (if index = 0 then first else cont) ctx.base
          [ { text = Block_line.to_string line; style = ctx.base } ])
      lines
  | Block.Link_reference_definition _ -> []
  | Block.List (list, _) ->
    let start =
      match List'.type' list with
      | `Ordered (start, _) -> start
      | `Unordered _ -> 1
    in
    let rec loop index is_first acc = function
      | [] -> List.rev acc
      | (item, _) :: rest ->
        let marker =
          match List'.type' list with
          | `Unordered _ -> "- "
          | `Ordered _ -> Printf.sprintf "%d. " (start + index)
        in
        let task_prefix =
          match List_item.ext_task_marker item with
          | None -> ""
          | Some (uchar, _) -> (
            match List_item.task_status_of_task_marker uchar with
            | `Unchecked -> "[ ] "
            | `Checked -> "[x] "
            | `Cancelled -> "[~] "
            | `Other u ->
              "[" ^ Zed_char.to_utf8 (Zed_char.unsafe_of_uChar u) ^ "] ")
        in
        let item_prefix_base = if is_first then first else cont in
        let item_first = item_prefix_base ^ marker ^ task_prefix in
        let item_cont =
          item_prefix_base
          ^ String.make (display_width (marker ^ task_prefix)) ' '
        in
        let lines =
          render_block_pc ctx ~first:item_first ~cont:item_cont
            (List_item.block item)
        in
        loop (index + 1) false (List.rev_append lines acc) rest
    in
    loop 0 true [] (List'.items list)
  | Block.Ext_table (table, _) -> render_table ctx first cont table
  | Block.Ext_footnote_definition (footnote, _) ->
    let label = Footnote.label footnote in
    let label_text = Label.text_to_string label in
    let label_prefix =
      (if label_text = "" then "[^?]" else "[" ^ label_text ^ "]") ^ ": "
    in
    render_block_pc ctx ~first:(first ^ label_prefix)
      ~cont:(cont ^ String.make (display_width label_prefix) ' ')
      (Footnote.block footnote)
  | _ -> []

and render_table ctx first cont (table : Cmarkit.Block.Table.t) =
  let open Cmarkit in
  let open Block in
  let col_count = max 1 (Table.col_count table) in
  let header_cells = ref [] in
  let data_rows = ref [] in
  let aligns = ref (List.init col_count (fun _ -> None)) in
  let add_cell inline = render_inlines_flat ctx ctx.base inline in
  let pad_cells cells =
    let rec loop count acc = function
      | [] when count < col_count -> loop (count + 1) ([] :: acc) []
      | [] -> List.rev acc
      | cell :: rest -> loop (count + 1) (cell :: acc) rest
    in
    loop 0 [] cells
  in
  List.iter
    (fun (row, _blanks) ->
      match fst row with
      | `Header cells ->
        let rendered = pad_cells (List.map (fun (inline, _) -> add_cell inline) cells) in
        if !header_cells = [] then header_cells := rendered
        else data_rows := rendered :: !data_rows
      | `Data cells -> data_rows := pad_cells (List.map (fun (inline, _) -> add_cell inline) cells) :: !data_rows
      | `Sep seps ->
        aligns :=
          List.init col_count (fun index ->
            if index < List.length seps then
              let align, _count = fst (List.nth seps index) in
              align
            else None))
    (Table.rows table);
  let data_rows = List.rev !data_rows in
  let aligns = !aligns in
  let natural_widths =
    List.init col_count (fun col ->
      let widths =
        List.map
          (fun row -> if col < List.length row then List.nth row col else [])
          (!header_cells :: data_rows)
      in
      List.fold_left
        (fun maximum cell_spans ->
          max maximum (display_width (List.fold_left (fun t span -> t ^ span.text) "" cell_spans)))
        3 widths)
  in
  let col_widths =
    match ctx.width with
    | None -> natural_widths
    | Some width ->
      let width = max 1 width in
      let overhead = 3 * col_count - 1 in
      if width <= overhead then List.init col_count (fun _ -> 1)
      else
        let budget = width - overhead in
        let natural_sum = List.fold_left (+) 0 natural_widths in
        if natural_sum <= budget then natural_widths
        else
          (* Shrink the widest column first, keeping each at least 1, so
             narrow columns keep their natural width. *)
          let widths = ref natural_widths in
          let rec shrink () =
            if List.fold_left (+) 0 !widths <= budget then ()
            else
              let rec widest index best = function
                | [] -> best
                | w :: rest ->
                  if index > best && w > List.nth !widths best then
                    widest (index + 1) index rest
                  else widest (index + 1) best rest
              in
              let index = widest 0 0 !widths in
              if List.nth !widths index <= 1 then ()
              else (
                widths :=
                  List.mapi
                    (fun i w -> if i = index then w - 1 else w)
                    !widths;
                shrink ())
          in
          shrink ();
          !widths
  in
  let separator_line =
    List.map
      (fun width ->
        [ { text = " "; style = ctx.base };
          { text = String.make width '-'; style = ctx.base };
          { text = " "; style = ctx.base } ])
      col_widths
    |> join_table_row ctx.base
  in
  let render_row cells =
    let wrapped =
      List.mapi
        (fun col cell_spans ->
          wrap_cell ~width:(List.nth col_widths col) cell_spans)
        cells
    in
    let height =
      List.fold_left (fun maximum lines -> max maximum (List.length lines)) 1 wrapped
    in
    List.init height (fun row_index ->
      List.mapi
        (fun col lines ->
          let subline =
            if row_index < List.length lines then List.nth lines row_index else []
          in
          let text = List.fold_left (fun t span -> t ^ span.text) "" subline in
          let pad = max 0 (List.nth col_widths col - display_width text) in
          let padded =
            match List.nth aligns col with
            | Some `Right ->
              [ { text = String.make pad ' '; style = ctx.base } ] @ subline
            | Some `Center ->
              let left_pad = pad / 2 in
              let right_pad = pad - left_pad in
              [ { text = String.make left_pad ' '; style = ctx.base } ] @ subline
              @ [ { text = String.make right_pad ' '; style = ctx.base } ]
            | _ ->
              subline @ [ { text = String.make pad ' '; style = ctx.base } ]
          in
          [ { text = " "; style = ctx.base } ] @ padded
          @ [ { text = " "; style = ctx.base } ])
        wrapped
      |> join_table_row ctx.base)
  in
  let rows =
    match !header_cells with
    | [] -> List.concat_map render_row data_rows
    | header -> render_row header @ [ separator_line ] @ List.concat_map render_row data_rows
  in
  List.mapi
    (fun index line ->
      prefix_line (if index = 0 then first else cont) ctx.base line)
    rows

and join_table_row style cells =
  let rec build = function
    | [] -> []
    | [ cell ] -> cell
    | cell :: rest -> cell @ [ { text = "|"; style } ] @ build rest
  in
  build cells

let render_with_style ?width style text =
  let sanitized = sanitize text in
  let doc = Cmarkit.Doc.of_string ~strict:false ~layout:true sanitized in
  let ctx =
    { base = style; defs = Cmarkit.Doc.defs doc; width }
  in
  let block = Cmarkit.Doc.block doc in
  let lines =
    match block with
    | Cmarkit.Block.Blocks (blocks, _) ->
      render_blocks_pc ctx ~first:"" ~cont:"" blocks
    | _ -> render_block_pc ctx ~first:"" ~cont:"" block
  in
  let lines =
    List.map
      (List.map (fun (span : span) ->
           { span with text = sanitize_line span.text }))
      lines
  in
  match width with
  | None -> lines
  | Some width -> wrap_lines ~width:(max 1 width) lines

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
