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

(** [sanitize] escapes terminal controls and malformed UTF-8. *)
val sanitize : string -> string
val display_width : string -> int
val clip : offset:int -> width:int -> string -> string

(** [render] parses the supported Markdown subset into styled lines. *)
val render : string -> line list
val plain : line -> string

(** [wrap] wraps a styled line to the requested display width. *)
val wrap : width:int -> line -> line list
val wrap_lines : width:int -> line list -> line list
val lines_text : line list -> string list
