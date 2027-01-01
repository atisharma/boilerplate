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

(** The single raw-history recovery note appended to every non-empty summary. *)
val recovery_note : string

(** Maximum number of characters in a finalized summary, including the recovery
    note. Truncation preserves UTF-8 boundaries. *)
val max_summary_chars : int

(** Trim, remove any embedded recovery note, bound the body, and append exactly
    one recovery note when the result is non-empty. The complete result is at
    most [max_summary_chars] characters. *)
val finalize_summary : string -> string

(** Instruction for a model rewriting a draft summary into a structured handoff
    brief of under 14,000 characters. *)
val handoff_prompt : string

(** Prompt text containing the draft summary to hand to a model. *)
val handoff_request : plan -> string

(** [plan] returns [Error nothing_to_compact] when fewer than three projected
    messages, no user message, or the requested retained user turns leave
    nothing to remove. Negative keep counts behave as zero. *)
val plan : Session.t -> keep_user_turns:int -> (plan, string) result
val with_open_todos : Session.t -> string -> (string, string) result
