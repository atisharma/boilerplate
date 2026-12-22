(** Process-global cancellation and best-effort child-tree termination.
    Atomic state is shared by signal handlers and worker threads. *)

val cancellation_message : string

val cancel_requested : unit -> bool

(** Clear the flag without signalling registered children. *)
val reset_cancel : unit -> unit

(** Set the cancellation flag and signal registered process trees. Signalling
    is best effort: ESRCH and other Unix errors are ignored, and procfs
    discovery failure can omit descendants. Termination sends TERM, waits
    briefly, then sends KILL and polls for up to about one second. *)
val request_cancel : unit -> unit

(** Drop registrations inherited across fork; the child owns only its
    subsequent children. *)
val clear_active : unit -> unit

(** Track a child owned by the caller. [pid] must be positive or
    [Invalid_argument] is raised. The returned release function is idempotent
    and must run after the child is reaped or abandoned. [group_fallback]
    permits process-group signalling when procfs is unavailable and requires
    the child to lead an isolated process group. *)
val track_pid : ?group_fallback:bool -> int -> (unit -> unit)

(** Terminate a child tree, with the same isolated-group fallback rule. *)
val terminate_process_tree : ?group_fallback:bool -> int -> unit
