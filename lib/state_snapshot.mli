(** Bounded read-only state projection for the model-facing state tool. *)

(** [project ?metadata ?usage ?model_calls ~session_dir ~id ()] returns safe
    active-session fields: session id and display name, effective model/profile/
    thinking when known, prompt source summary, context/usage counters, and
    compaction status, plus network, session-header network, sandbox mounts,
    reranker status, and runtime validity/error fields. It never exposes prompt
    contents, arbitrary RPC data, host-only mount paths, or credential values. *)
val project :
  ?metadata:Model_profile.metadata ->
  ?usage:Model.usage ->
  ?model_calls:int ->
  session_dir:string -> id:string -> unit ->
  (Yojson.Basic.t, string) result
