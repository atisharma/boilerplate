(** Forked subagent execution with bounded batches and lineage metadata.

    [tasks] must be non-empty. Tasks run in batches of four, concurrently within
    a batch and in input order in the returned output. A fresh deadline is
    computed for each batch; the effective timeout is not a whole-invocation
    budget. A batch error prevents later batches, while children in the failing
    batch are still reaped. *)

(** Execute tasks with an optional tool allowlist and capability.

    [timeout_seconds] must be positive. It overrides
    [BOILERPLATE_SUBAGENT_TIMEOUT] for this invocation and defaults to 600
    seconds when the override and environment variable are both absent.
    Invalid values are errors. The override is not written to the child
    environment. Tool-enabled children use the turn limit resolved by
    [subagent_max_turns]. The result contains
    [[Task N]]-labelled replies in task order. [role] and [role_prompt] are
    optional metadata/heading inputs supplied by the caller. [role_prompt] is
    caller-loaded raw Markdown; omitted means no role prompt. Subagent does
    not resolve roles, merge role defaults, or load prompt files. The [tools],
    [profile], and [thinking] arguments are the effective values supplied by
    the caller. [resume_from] optionally names a previous child session owned by
    [parent_id]; its non-usage entries seed the new child transcript before the
    new task. Unmatched copied tool calls receive explicit error results before
    continuing. A blocking timeout error includes [sessionId=<child id>] for use
    as [resume_from]. A child result-write failure is returned as an error with a
    write diagnostic when the error channel is writable. *)
val execute_detailed :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  ?role:string ->
  ?role_prompt:string ->
  ?resume_from:string ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output * Yojson.Basic.t, string) result

(** Resolve the effective tool-enabled subagent turn limit from
    [BOILERPLATE_SUBAGENT_MAX_TURNS], [BOILERPLATE_MAX_TURNS], or the default
    of 250. Invalid values are errors. *)
val subagent_max_turns : unit -> (int, string) result

(** As [execute_detailed], with explicit profile and thinking selection.
    Successful details include top-level depth, maximum depth, lineage, parent,
    allowed tools, effective timeout, agent, and a [children] array. Each child
    record includes its ID, capabilities, profile, thinking, agent, depth, full
    lineage, parent, and effective timeout. *)
val execute_detailed_with_options :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  ?role:string ->
  ?role_prompt:string ->
  ?resume_from:string ->
  profile:string option -> thinking:string option ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output * Yojson.Basic.t, string) result

(** Execute tool-less tasks with explicit profile and thinking selection and
    the configured timeout. Returns only the tool output. *)
val execute_with_options :
  profile:string option -> thinking:string option -> session_dir:string -> parent_id:string ->
  provider_model:string -> models_path:string -> tasks:string list ->
  (Tool.output, string) result

(** Return the number of active child subagents owned by this process. *)
val active_count : unit -> int

(** Set the callback invoked with the new count whenever an active child is
    added or removed. *)
val set_active_count_listener : (int -> unit) -> unit

(** Compatibility wrapper returning only the tool output. Depth and lineage
    are validated before spawning. At the root, depth is zero and lineage is
    empty; at positive depth, lineage contains exactly [depth + 1] IDs and ends
    at [parent_id]. Child sessions and workspaces are distinct. *)
val execute :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  ?role:string ->
  ?role_prompt:string ->
  ?resume_from:string ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output, string) result

(** Start at most four independent background children without waiting for
    their replies. [action] is [start] by default and is also used for [resume]
    result details and task-limit errors. [resume_from] has the same
    transcript-seeding meaning as for
    [execute_detailed]. The returned details contain bounded child handles and
    the optional role name at top level and on each child. *)
val start_detailed_with_options :
  ?action:string ->
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  ?role:string ->
  ?role_prompt:string ->
  ?resume_from:string ->
  profile:string option -> thinking:string option ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output * Yojson.Basic.t, string) result

(** Return process-scoped status for children owned by [parent_id] in
    [session_dir]. An optional id filters by child id or session id. *)
val status_detailed :
  session_dir:string -> parent_id:string -> ?id:string -> unit ->
  (Tool.output * Yojson.Basic.t, string) result

(** Return structured snapshots for only the running children owned by
    [parent_id] in [session_dir]. Each snapshot includes the child id, phase,
    last tool, and partial text when available. *)
val active_status :
  session_dir:string -> parent_id:string -> unit ->
  (Yojson.Basic.t list, string) result

(** Enqueue a bounded steering message for one running child. The result
    includes [steerQueued] and the 0-based [steerSequence] assigned to the
    message. *)
val steer_detailed :
  session_dir:string -> parent_id:string -> id:string -> message:string ->
  (Tool.output * Yojson.Basic.t, string) result

(** Cancel only the selected running child and return its terminal snapshot.
    Cancelling an already terminal child returns that snapshot with
    [alreadyFinished=true]. An optional [reason] (at most 256 bytes,
    non-empty after trimming) is recorded as [cancelReason] only when the
    child was still running. *)
val cancel_detailed :
  session_dir:string -> parent_id:string -> id:string -> ?reason:string ->
  unit -> (Tool.output * Yojson.Basic.t, string) result

(** Read the transcript of a child by id, reusing [Recall.read_session].
    Tracked children are resolved in their own [session_dir]; untracked
    ids fall back to the parent's [session_dir] only when the session
    header records [parent_id] as the subagent parent. [tail] selects
    the last entry of kind [message]. *)
val read_detailed :
  tail:bool -> session_dir:string -> parent_id:string -> id:string ->
  entry_id:string option -> offset:int option -> limit:int option ->
  (Tool.output * Yojson.Basic.t, string) result

(** Block until the selected tracked child reaches a terminal status or
    the wait deadline passes. The deadline is [now + timeout_seconds]
    when supplied, otherwise the child's own deadline; the child's
    deadline is never mutated. On expiry the current snapshot is
    returned with [waitedTimedOut=true] and [waitedSeconds], not an
    error. Returns a status snapshot only; use [read_detailed] for the
    full transcript. *)
val wait_detailed :
  session_dir:string -> parent_id:string -> id:string -> ?timeout_seconds:int ->
  unit -> (Tool.output * Yojson.Basic.t, string) result
