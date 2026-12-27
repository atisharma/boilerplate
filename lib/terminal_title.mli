(** Set the terminal window title to the active session name. *)

(** Sanitise a title for an OSC 2 escape sequence: drop ASCII C0 controls,
    DEL, UTF-8-encoded C1 controls, and malformed UTF-8 sequences, and
    truncate at a UTF-8 character boundary within 256 bytes. *)
val sanitize : string -> string

(** Emit an OSC 2 title sequence on stdout when stdout is a TTY, TERM is not
    [dumb], the sanitised title is non-empty, and it differs from the last
    title set in this process. Write failures are ignored. *)
val set : string -> unit
