(** Pure todo data structures and parsing, independent of Store. *)

type status = Pending | In_progress | Completed | Cancelled

type item = {
  todo_id : string;
  text : string;
  status : status;
  sequence : int;
}

val status_to_string : status -> string
val status_of_string : string -> (status, string) result
val validate_text : string -> (string, string) result
val validate_id : string -> (string, string) result
val current_items : ?skip_invalid:bool -> Session.entry list -> (item list, string) result
val render_open : item list -> string
val render : item list -> string
