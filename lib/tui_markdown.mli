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

type style = {
  bold : bool;
  italic : bool;
  code : bool;
  tone : tone;
}

type span = { text : string; style : style }
type line = span list

val default_style : style
val sanitize : string -> string
val display_width : string -> int
val clip : offset:int -> width:int -> string -> string
val render : string -> line list
val plain : line -> string
val wrap : width:int -> line -> line list
val wrap_lines : width:int -> line list -> line list
val lines_text : line list -> string list
