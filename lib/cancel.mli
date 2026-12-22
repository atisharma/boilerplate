val cancellation_message : string

val cancel_requested : unit -> bool
val reset_cancel : unit -> unit
val request_cancel : unit -> unit

(** Drop registrations inherited across fork; the child owns only its
    subsequent children. *)
val clear_active : unit -> unit

(** Track a child owned by the caller. The returned release function is
    idempotent and must run after the child is reaped or abandoned.
    [group_fallback] permits process-group signalling when procfs is
    unavailable and requires the child to lead an isolated process group. *)
val track_pid : ?group_fallback:bool -> int -> (unit -> unit)

(** Terminate a child tree, with the same isolated-group fallback rule. *)
val terminate_process_tree : ?group_fallback:bool -> int -> unit
