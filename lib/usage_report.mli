(** Usage metrics and reference-based subagent rollups for RPC state.

    Each model call remains recorded only in the session that made it. The
    aggregate follows subagent tool-result child references recursively and
    never writes usage into the parent session. *)

type metrics = {
  model_calls : int;
  usage : Model.usage;
  usage_records : int;
  total_tokens : int;
}

type aggregate = {
  session : Session.t;
  own : metrics;
  subagents : metrics;
  inclusive : metrics;
  subagent_usage_unknown : bool;
}

val cache_hit_rate : metrics -> float option
val cost_totals : metrics -> float option * float option

(** [aggregate_session] reads [id] and its referenced descendants. A missing or
    unreadable descendant contributes unknown cost and sets
    [subagent_usage_unknown], rather than being treated as a zero-cost session.
    Token and call fields for that descendant are unavailable; the boolean
    makes that partial subagent component explicit. *)
val aggregate_session :
  session_dir:string -> id:string -> (aggregate, string) result
