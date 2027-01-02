(** Set the terminal window title to the active session name. *)

(** Sanitise a title for an OSC 2 escape sequence: drop ASCII C0 controls,
    DEL, UTF-8-encoded C1 controls, and malformed UTF-8 sequences, and
    truncate at a UTF-8 character boundary within 256 bytes. *)
val sanitize : string -> string

(** The configured title prefix from [BOILERPLATE_TITLE_PREFIX], including the
    trailing separator space, or the empty string when unset. *)
val title_prefix : unit -> string

(** Combine a prefix and a title, sanitising the result for OSC 2. *)
val compose : prefix:string -> string -> string

(** Emit an OSC 2 title sequence on stdout when stdout is a TTY, TERM is not
    [dumb], the sanitised title is non-empty, and it differs from the last
    title set in this process. Write failures are ignored. *)
val set : string -> unit

(** Emit an empty OSC 2 title on stdout under the same TTY and TERM guard as
    [set], but only when [set] has recorded a non-empty title. Clear the cached
    title and ignore write failures. *)
val reset : unit -> unit
