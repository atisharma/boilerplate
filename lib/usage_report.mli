(** Usage metrics and reference-based subagent rollups for RPC state.

    Each model call's usage remains recorded only in the session that made it.
    The aggregate follows subagent tool-result child references recursively and
    never writes usage into the parent session. *)

type metrics
type model_total
type aggregate

val session : aggregate -> Session.t
val own : aggregate -> metrics
val subagents : aggregate -> metrics
val inclusive : aggregate -> metrics
val subagent_usage_unknown : aggregate -> bool
val model_breakdown : aggregate -> model_total list
val model_metadata : model_total -> Model_profile.metadata option
val model_metrics : model_total -> metrics

val model_calls : metrics -> int
val prompt_tokens : metrics -> int option
val completion_tokens : metrics -> int option
val cached_prompt_tokens : metrics -> int option
val cache_creation_tokens : metrics -> int option
val usage_records : metrics -> int
val total_tokens : metrics -> int
val cache_hit_rate : metrics -> float option
val cost_totals : metrics -> float option * float option

(** [aggregate_session] reads [id] and its referenced descendants. A missing or
    unreadable descendant contributes unknown cost and sets
    [subagent_usage_unknown], rather than being treated as a zero-cost session.
    Token and call fields for that descendant are unavailable; numeric token
    and call sums are partial while the boolean is true. *)
val aggregate_session :
  session_dir:string -> id:string -> (aggregate, string) result
