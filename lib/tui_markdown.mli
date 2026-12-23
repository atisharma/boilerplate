(** Safe, styled Markdown text for the full-screen client. *)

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

val default_style : style

(** [sanitize] escapes terminal controls and malformed UTF-8. *)
val sanitize : string -> string
val display_width : string -> int
val clip : offset:int -> width:int -> string -> string

(** [render_with_style base text] parses the supported Markdown subset into
    styled lines, using [base] for ordinary text. Inline and display math use
    the distinct [Math] tone; display math is indented and delimiters are
    removed. Malformed math remains source text. Intraword underscores stay
    literal, so identifiers such as [memory_delete] are not emphasized. *)
val render_with_style : style -> string -> line list

(** [render] parses Markdown with [default_style]. *)
val render : string -> line list

(** [render_code_block style text] renders raw text as indented code lines
    without interpreting Markdown. *)
val render_code_block : style -> string -> line list
val plain : line -> string

(** [wrap] wraps a styled line to the requested display width. *)
val wrap : width:int -> line -> line list
val wrap_lines : width:int -> line list -> line list
val lines_text : line list -> string list
