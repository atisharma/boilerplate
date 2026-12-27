(** Transcript, editor, selector, footer, and viewport layout for the TUI. *)

(** [transcript_lines] renders compact entries with blank separators between
    entries except consecutive tool results, explicit
    thinking/error labels, raw tool-result code blocks, and an empty-state hint.
    When [spinner] is supplied during active generation, it adds a compact
    streaming hint. *)
val transcript_lines :
  ?spinner:string -> Tui_state.t -> width:int -> Tui_markdown.line list

(** [footer_lines] labels the queue total and staged image count, formats token
    counts compactly in K from 1000 upward, and uses a compact status on narrow
    terminals. [separator] adds a U+2500 box-drawing divider row. *)
val footer_lines :
  ?separator:bool -> Tui_state.t -> image_count:int -> width:int ->
  Tui_markdown.line list

(** [editor_lines] renders the editor without a prompt prefix. [framed] adds a
    U+2500 box-drawing divider when at least two rows are available. The
    returned cursor coordinates include that divider. *)
val editor_lines :
  ?framed:bool -> Tui_editor.t -> width:int -> height:int ->
  Tui_markdown.line list * (int * int) option

(** [selector_lines] renders the resume selector: a heading naming the
    Up/Down, PageUp/PageDown, Right/Left, Enter, and Esc keys, then one row per
    visible selector row with the current marker, selection marker, indentation,
    tree marker, clipped id column, and display name. *)
val selector_lines :
  Tui_sessions.selector -> current_id:string -> width:int -> Tui_markdown.line list

(** [viewport] clips and pads source lines to the requested height. When
    [indicator] is supplied, one row is reserved for a non-colour scroll cue. *)
val viewport :
  ?indicator:string -> top:int -> height:int -> Tui_markdown.line list ->
  Tui_markdown.line list
val scroll_offset : total_lines:int -> height:int -> offset:int -> int

type viewport_plan = {
  offset : int;
  top : int;
  content_height : int;
  indicator : string option;
}

(** [plan_viewport] computes the clamped offset, source top, content height,
    and optional indicator for a transcript viewport. The requested indicator
    is retained only while the offset is away from the bottom. *)
val plan_viewport :
  total_lines:int -> height:int -> offset:int -> indicator:string option ->
  viewport_plan

(** Image rendering is pure. [color:false] suppresses ANSI style attributes
    while retaining the same text and layout. [theme] defaults to [Dark]. *)
val lines_image :
  ?color:bool -> ?theme:Terminal_style.theme -> width:int ->
  Tui_markdown.line list -> Notty.image
val line_image :
  ?color:bool -> ?theme:Terminal_style.theme -> width:int ->
  Tui_markdown.line -> Notty.image
