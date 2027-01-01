(** Process-local repeat-read metadata, separated by session and subagent.
    Values contain file metadata and result digests, never file contents. *)

type paging =
  | Whole
  | Line_range of int * int
  | Byte_range of int * int

(** Record a successful read as pending visibility. The digest identifies the
    exact model-facing result that must remain visible before a stub is allowed. *)
val record :
  session_dir:string -> id:string -> call_id:string -> path:string -> paging:paging ->
  mtime:float -> size:int -> result_text:string -> unit

(** Return true only for a visible, unchanged read with the same canonical path
    and paging range. *)
val unchanged :
  session_dir:string -> id:string -> path:string -> paging:paging ->
  mtime:float -> size:int -> bool

(** Mark a recorded result visible when the final, possibly offloaded, output
    still has the recorded digest. *)
val mark_visible :
  session_dir:string -> id:string -> call_id:string -> result_text:string -> unit

(** Retain only entries whose original result is still visible. Pending entries
    remain pending; entries whose visible body was compacted or evicted are
    removed. [visible_results] contains [(tool_call_id, result_text)] pairs. *)
val reconcile :
  session_dir:string -> id:string -> visible_results:(string * string) list -> unit

(** Forget one conversation, all conversations, or inherited state after fork. *)
val reset : session_dir:string -> id:string -> unit
val reset_all : unit -> unit
val reset_after_fork : unit -> unit
