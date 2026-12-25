(** Terminal ANSI styling policy. This module performs no environment reads or I/O. *)

type mode = Auto | Always | Never

type theme = Light | Dark

val default_theme : theme
val opposite_theme : theme -> theme
val theme_name : theme -> string
val parse_theme : string -> theme option

val color_enabled :
  mode:mode ->
  stdout_isatty:bool ->
  term:string option ->
  no_color:string option ->
  bool
