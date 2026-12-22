(** Deterministic extractive compaction over the selected session context.
    Compaction summaries use the role [unknown] when a message has no string
    role, unlike normal Context projection, which rejects that message. *)

type plan = {
  (* Empty means that every retained message is summarized; automatic
     compaction writes this sentinel, while manual compact rejects it. *)
  first_kept_entry_id : string;
  summary : string;
}

(** Stable no-op diagnostic shared by planners, stores, and agent loops. *)
val nothing_to_compact : string
val is_nothing_to_compact : string -> bool

(** [plan] returns [Error nothing_to_compact] when fewer than three projected
    messages, no user message, or the requested retained user turns leave
    nothing to remove. Negative keep counts behave as zero. *)
val plan : Session.t -> keep_user_turns:int -> (plan, string) result
