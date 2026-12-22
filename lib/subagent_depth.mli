(** Depth, ancestry, and cycle checks shared by subagent dispatch and summaries.

    [current_context] reads the internal environment variables. The root has
    depth zero and an empty lineage. At positive depth, the full ancestry has
    exactly [depth + 1] ids and ends at [parent_id]. The root's first child
    transition explicitly adds the parent and child ids. *)

val max_depth : unit -> (int, string) result
val current_depth : unit -> (int, string) result
val current_lineage : unit -> (string list, string) result

val current_context :
  parent_id:string -> (int * int * string list, string) result

val validate_invocation : depth:int -> max_depth:int -> (unit, string) result

val validate_allowlist :
  depth:int -> max_depth:int -> tools:string list -> (unit, string) result

val child_context :
  parent_id:string -> child_id:string -> depth:int -> lineage:string list ->
  (int * string list, string) result

val summary_fields : unit -> string list
