(** Terminal ANSI styling policy. This module performs no environment reads or I/O. *)

type mode = Auto | Always | Never

val color_enabled :
  mode:mode ->
  stdout_isatty:bool ->
  term:string option ->
  no_color:string option ->
  bool
