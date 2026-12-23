(** Depth, ancestry, and cycle checks shared by subagent dispatch and summaries.

    [current_context] reads the internal environment variables. The root has
    depth zero and an empty lineage. At positive depth, the full ancestry has
    exactly [depth + 1] ids and ends at [parent_id]. The root's first child
    transition explicitly adds the parent and child ids. *)

(** Read [BOILERPLATE_SUBAGENT_MAX_DEPTH], defaulting to 1. The value must be a
    positive integer. *)
val max_depth : unit -> (int, string) result

(** Read [BOILERPLATE_SUBAGENT_DEPTH], defaulting to zero. The value must be a
    non-negative integer. *)
val current_depth : unit -> (int, string) result

(** Read [BOILERPLATE_SUBAGENT_LINEAGE] as comma-separated session IDs.
    Empty input means an empty lineage; malformed IDs and duplicate IDs are
    errors. [current_context] and [child_context] perform ancestry and cycle
    invariant checks. *)
val current_lineage : unit -> (string list, string) result

(** Validate the current depth, maximum depth, and full lineage against
    [parent_id], returning [(depth, max_depth, lineage)]. *)
val current_context :
  parent_id:string -> (int * int * string list, string) result

(** Reject invocation when [depth] has reached [max_depth]. *)
val validate_invocation : depth:int -> max_depth:int -> (unit, string) result

(** Reject a [subagent] allowlist entry unless another nesting level remains. *)
val validate_allowlist :
  depth:int -> max_depth:int -> tools:string list -> (unit, string) result

(** Compute the child depth and full ancestry, rejecting invalid IDs and
    cycle/re-entry before a child process is spawned. *)
val child_context :
  parent_id:string -> child_id:string -> depth:int -> lineage:string list ->
  (int * string list, string) result

(** Return only [depth=N] and [max_depth=N] summary fields. Invalid environment
    values produce [depth=invalid] or [max_depth=invalid]. Ancestry and lineage
    are not included in this summary. *)
val summary_fields : unit -> string list
