(** Sandboxed command execution with bounded output capture. *)

type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
  truncated : bool;
}

(** Maximum captured bytes per stream: 1,048,576. Overflow appends the marker
    "\n[output truncated]", sets [truncated], and preserves the exit status. *)
val max_output_bytes : int

type visible_mount = {
  path : string;
  access : string;
  kind : string;
}

type capability = {
  execute :
    session_dir:string -> id:string -> argv:string list -> (output, string) result;
  execute_with_timeout :
    session_dir:string -> id:string -> timeout_seconds:int -> argv:string list ->
    (output, string) result;
}

(** Return configured mounts visible at the same absolute sandbox paths.
    Secrets are marked with kind [secrets] and access [read-only]. Structural
    path validation is performed without executing a sandbox. *)
val visible_mounts :
  ?session_dir:string -> unit -> (visible_mount list, string) result

(** The process-backed capability used by [Tool]. *)
val default_capability : capability

(** Execute [argv] through the configured sandbox and [/usr/bin/timeout].

    [argv] must be non-empty. [BOILERPLATE_SANDBOX] must name a runnable
    executable. Without a project attachment, [<id>.workspace] must be an
    existing direct, canonical child of [session_dir]. With a project
    attachment, the session directory is canonicalized and the workspace path
    is passed through without requiring or canonicalizing it; this permits
    project edits without a session workspace. An existing direct
    [<id>.results] child is passed to the wrapper and read-only bound at
    [/opt/boilerplate-results]. Stdout and stderr each have the bound above.
    Validation, process, and capture failures return [Error]; nonzero command
    statuses remain output. *)
val execute : session_dir:string -> id:string -> argv:string list -> (output, string) result

(** Like [execute], with a positive [timeout_seconds] overriding
    [BOILERPLATE_TOOL_TIMEOUT] / [sandbox] [tool_timeout_seconds] for this call
    (default 30 seconds). *)
val execute_with_timeout :
  session_dir:string -> id:string -> timeout_seconds:int -> argv:string list ->
  (output, string) result

(** Process-scoped persistent command lifecycle. The registry is keyed by the
    canonical session directory and [id], holds at most eight entries per key,
    and is not shared across agent-process restarts. *)
type persistent_status = Running | Exited | Timed_out | Stopped

type persistent_snapshot = {
  process_id : string;
  process_status : persistent_status;
  process_exit_code : int option;
  process_stdout : string;
  process_stderr : string;
  process_truncated : bool;
  stdout_bytes : int;
  stderr_bytes : int;
  process_timeout_seconds : int option;
}

val persistent_status_name : persistent_status -> string

(** Start [argv] through the configured sandbox with EOF on stdin. An omitted
    timeout means no deadline; a positive timeout is a total-runtime deadline. *)
val start_persistent :
  session_dir:string -> id:string -> process_id:string ->
  timeout_seconds:int option -> argv:string list ->
  (persistent_snapshot, string) result

val persistent_status :
  session_dir:string -> id:string -> process_id:string ->
  (persistent_snapshot, string) result

val persistent_output :
  session_dir:string -> id:string -> process_id:string ->
  (persistent_snapshot, string) result

(** Stop a running command and return its final snapshot. The Boolean result is
    true when the command had already reached a terminal state. *)
val stop_persistent :
  session_dir:string -> id:string -> process_id:string ->
  (persistent_snapshot * bool, string) result
