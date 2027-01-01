(** Transcript, editor, selector, footer, and viewport layout for the TUI. *)

(** [transcript_lines] renders compact entries with blank separators between
    entries except consecutive tool results, explicit
    thinking/error labels, raw tool-result code blocks, and an empty-state hint.
    When [spinner] is supplied during active generation, it adds a compact
    streaming hint. Active timed tool entries recompute their elapsed suffix on
    each render; [now] supplies the display clock and defaults to the current
    time. *)
val transcript_lines :
  ?spinner:string -> ?now:float -> Tui_state.t -> width:int ->
  Tui_markdown.line list

(** Opaque cache for rendered transcript lines without the spinner. *)
type transcript_cache

val transcript_cache_empty : unit -> transcript_cache

(** [transcript_lines_cached ~cache ?spinner state ~width] returns rendered
    lines and the cache to retain. An unchanged session, transcript revision,
    thinking visibility, and width reuse the rendered transcript except while a
    timed tool call is active; [spinner] is rendered for each call. *)
val transcript_lines_cached :
  cache:transcript_cache -> ?spinner:string -> ?now:float -> Tui_state.t ->
  width:int -> Tui_markdown.line list * transcript_cache

(** [footer_lines] labels the queue total and staged image count, formats token
    counts compactly in K from 1000 upward, and uses a compact status on narrow
    terminals. The active-subagent and open-todo counts are rendered here, not
    by the spinner. The narrow tier uses the same explicit todo:N field.
    [separator] adds a U+2500 box-drawing divider row. *)
val footer_lines :
  ?separator:bool -> Tui_state.t -> image_count:int -> width:int ->
  Tui_markdown.line list

(** [editor_lines] renders the editor without a prompt prefix. [framed] adds a
    U+2500 box-drawing divider when at least two rows are available. Wrapping
    defaults to on; [wrap:false] retains clipping. The returned cursor
    coordinates include that divider. *)
val editor_lines :
  ?framed:bool -> ?wrap:bool -> Tui_editor.t -> width:int -> height:int ->
  Tui_markdown.line list * (int * int) option

(** [editor_line_count] returns the visual content-row count used to size the
    input. With [wrap:false], it returns the logical line count. *)
val editor_line_count :
  ?wrap:bool -> Tui_editor.t -> width:int -> int

(** [editor_input_height] returns the desired input rows, including the divider,
    capped at eight content rows with wrapping and two without it. *)
val editor_input_height :
  ?wrap:bool -> Tui_editor.t -> width:int -> height:int -> int

(** [selector_lines] renders the resume selector: a heading naming the
    Up/Down or j/k, n new session, PageUp/PageDown, Right/Left, Enter, and Esc
    keys, then one row per visible selector row with the current marker,
    selection marker, indentation, tree marker, clipped id column, and display
    name. *)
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
