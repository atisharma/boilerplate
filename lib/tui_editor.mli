type t

val create : unit -> t
val text : t -> string
val lines : t -> string list
val set_text : t -> string -> unit
val insert : t -> Uchar.t -> unit
val insert_text : t -> string -> unit
val newline : t -> unit
val backspace : t -> unit
val delete : t -> unit
val left : t -> unit
val right : t -> unit
val word_left : t -> unit
val word_right : t -> unit
val up : t -> unit
val down : t -> unit
val home : t -> unit
val end_ : t -> unit
val bot : t -> unit
val eot : t -> unit
val kill_next_line : t -> unit
val kill_prev_line : t -> unit
val delete_word_left : t -> unit
val delete_word_right : t -> unit
val undo : t -> unit
val cursor_coordinates : t -> int * int
