(** Transcript, editor, selector, footer, and viewport layout for the TUI. *)

val transcript_lines : Tui_state.t -> width:int -> Tui_markdown.line list

(** [footer_lines] labels the queue total and staged image count. *)
val footer_lines :
  Tui_state.t -> image_count:int -> width:int -> Tui_markdown.line list
val editor_lines :
  Tui_editor.t -> width:int -> height:int ->
  Tui_markdown.line list * (int * int) option

(** [selector_lines] includes PageUp/PageDown navigation in its heading. *)
val selector_lines :
  Tui_sessions.selector -> current_id:string -> width:int -> Tui_markdown.line list

(** [viewport] clips and pads source lines to the requested height. *)
val viewport :
  top:int -> height:int -> Tui_markdown.line list -> Tui_markdown.line list
val scroll_offset : total_lines:int -> height:int -> offset:int -> int
val lines_image : width:int -> Tui_markdown.line list -> Notty.image
val line_image : width:int -> Tui_markdown.line -> Notty.image
