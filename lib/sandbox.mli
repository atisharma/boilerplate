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

type capability = {
  execute :
    session_dir:string -> id:string -> argv:string list -> (output, string) result;
  execute_with_timeout :
    session_dir:string -> id:string -> timeout_seconds:int -> argv:string list ->
    (output, string) result;
}

(** The process-backed capability used by [Tool]. *)
val default_capability : capability

(** Execute [argv] through the configured sandbox and [/usr/bin/timeout].

    [argv] must be non-empty. [OCAML_AGENT_SANDBOX] must name a runnable
    executable. Without a project attachment, [<id>.workspace] must be an
    existing direct, canonical child of [session_dir]. With an explicit or
    configured project attachment, the session directory must not equal or sit
    inside the project; the CLI default invocation-directory project is the
    exception and masks a nested session directory. The workspace path is
    passed through without requiring or canonicalizing it in project mode; this
    permits project edits without a session workspace. Stdout and stderr each
    have the bound above. Validation, process, and capture failures return
    [Error]; nonzero command statuses remain output. *)
val execute : session_dir:string -> id:string -> argv:string list -> (output, string) result

(** Like [execute], with a positive [timeout_seconds] overriding
    [OCAML_AGENT_TOOL_TIMEOUT] / [sandbox] [tool_timeout_seconds] for this call
    (default 30 seconds). *)
val execute_with_timeout :
  session_dir:string -> id:string -> timeout_seconds:int -> argv:string list ->
  (output, string) result
