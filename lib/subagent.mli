(** Forked subagent execution with bounded batches and lineage metadata.

    [tasks] must be non-empty. Tasks run in batches of four, concurrently within
    a batch and in input order in the returned output. A fresh deadline is
    computed for each batch; the effective timeout is not a whole-invocation
    budget. A batch error prevents later batches, while children in the failing
    batch are still reaped. *)

(** Execute tasks with an optional tool allowlist and capability.

    [timeout_seconds] must be positive. It overrides
    [OCAML_AGENT_SUBAGENT_TIMEOUT] for this invocation and defaults to 60
    seconds when the override and environment variable are both absent.
    Invalid values are errors. The override is not written to the child
    environment. Tool-enabled children use [OCAML_AGENT_SUBAGENT_MAX_TURNS],
    falling back to [OCAML_AGENT_MAX_TURNS], with default 20 when both are
    absent; invalid values are errors. The result contains
    [[Task N]]-labelled replies in task order. A child result-write failure is
    returned as an error with a write diagnostic when the error channel is
    writable. *)
val execute_detailed :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output * Yojson.Basic.t, string) result

(** As [execute_detailed], with explicit profile and thinking selection.
    Successful details include top-level depth, maximum depth, lineage, parent,
    allowed tools, effective timeout, and a [children] array. Each child record
    includes its ID, capabilities, profile, thinking, depth, full lineage,
    parent, and effective timeout. *)
val execute_detailed_with_options :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  profile:string option -> thinking:string option ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output * Yojson.Basic.t, string) result

(** Execute tool-less tasks with explicit profile and thinking selection and
    the configured timeout. Returns only the tool output. *)
val execute_with_options :
  profile:string option -> thinking:string option -> session_dir:string -> parent_id:string ->
  provider_model:string -> models_path:string -> tasks:string list ->
  (Tool.output, string) result

(** Compatibility wrapper returning only the tool output. Depth and lineage
    are validated before spawning. At the root, depth is zero and lineage is
    empty; at positive depth, lineage contains exactly [depth + 1] IDs and ends
    at [parent_id]. Child sessions and workspaces are distinct. *)
val execute :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output, string) result
