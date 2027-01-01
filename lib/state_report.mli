(** Readable projections of RPC get_state data shared by the terminal and TUI. *)

(** [entries data] formats a non-empty state object's fields as readable
    label/value pairs; returns [None] for other JSON values. *)
val entries : Yojson.Basic.t -> (string * string) list option

(** [text data] renders [entries data] as newline-separated
    [label: value] lines, or pretty JSON when [entries] is [None]. *)
val text : Yojson.Basic.t -> string

(** [cost_text data] renders the focused get_cost response as readable sections. *)
val cost_text : Yojson.Basic.t -> string

(** [subagents_text data] renders running child snapshots as one line each. *)
val subagents_text : Yojson.Basic.t -> string

(** [todo_text data] renders the non-cancelled todoItems array as lines. *)
val todo_text : Yojson.Basic.t -> string
