(** JSONL session persistence and capability-based mutation.

    Every operation whose name ends in [_unlocked] requires the caller to hold
    the corresponding [with_run_lock]. It does not acquire that run lock
    itself. Locked variants hold the per-append [<session>.lock] file across
    state-dependent reads, validation, and append; pure content-shape checks
    may occur before lock acquisition. Unlocked variants only serialize each
    individual read and append with the in-process [session_io_mutex]; their
    read-validate-append sequence is not atomic and has no cross-process
    transactional isolation without the run lock.

    The per-append lock and [with_run_lock] use the same [<session>.lock] file;
    do not nest them. Use the [_unlocked] operations inside [with_run_lock].
    [rollback] takes the per-append session lock and must not be called while
    holding [with_run_lock]. *)

type capability = {
  session_dir : string;
  session_path : string -> string;
  workspace_path : string -> string;
  create : id:string -> cwd:string -> (string, string) result;
  with_run_lock :
    id:string -> (unit -> (unit, string) result) -> (unit, string) result;
  read : id:string -> (Session.t, string) result;
  append_message :
    id:string -> role:string -> text:string -> (string, string) result;
  append_message_unlocked :
    id:string -> role:string -> text:string -> (string, string) result;
  append_message_content_unlocked :
    id:string -> role:string -> content:Yojson.Basic.t -> (string, string) result;
  append_message_with_thinking_unlocked :
    id:string -> role:string -> text:string -> thinking:string option ->
    (string, string) result;
  append_turn :
    id:string -> prompt:string -> reply:string -> (string * string, string) result;
  append_turn_unlocked :
    id:string -> prompt:string -> reply:string -> (string * string, string) result;
  append_turn_with_thinking_unlocked :
    id:string -> prompt:string -> reply:string -> thinking:string option ->
    (string * string, string) result;
  append_turn_content_unlocked :
    id:string -> prompt:Yojson.Basic.t -> reply:string -> (string * string, string) result;
  append_turn_content_with_thinking_unlocked :
    id:string -> prompt:Yojson.Basic.t -> reply:string -> thinking:string option ->
    (string * string, string) result;
  append_usage :
    id:string -> model_calls:int -> usage:Model.usage -> (string, string) result;
  append_usage_unlocked :
    id:string -> model_calls:int -> usage:Model.usage -> (string, string) result;
  append_usage_with_metadata :
    id:string -> model_calls:int -> usage:Model.usage ->
    metadata:Model_profile.metadata -> (string, string) result;
  append_usage_with_metadata_unlocked :
    id:string -> model_calls:int -> usage:Model.usage ->
    metadata:Model_profile.metadata -> (string, string) result;
  compact :
    id:string -> first_kept_entry_id:string -> summary:string -> (string, string) result;
  compact_unlocked :
    id:string -> first_kept_entry_id:string -> summary:string -> (string, string) result;
  compact_auto : id:string -> keep_user_turns:int -> (string, string) result;
  compact_auto_unlocked : id:string -> keep_user_turns:int -> (string, string) result;
  compact_auto_with_summary :
    id:string -> keep_user_turns:int -> summary:string -> (string, string) result;
  compact_auto_with_summary_unlocked :
    id:string -> keep_user_turns:int -> summary:string -> (string, string) result;
  rollback : id:string -> target_id:string -> (string, string) result;
  append_context_edit :
    id:string -> target_id:string -> replacement:Yojson.Basic.t -> (string, string) result;
  append_branch_summary : id:string -> summary:string -> (string, string) result;
  append_custom_message : id:string -> content:Yojson.Basic.t -> (string, string) result;
  append_todo :
    id:string -> todo_id:string -> text:string -> status:string -> sequence:int ->
    (string, string) result;
  append_todo_unlocked :
    id:string -> todo_id:string -> text:string -> status:string -> sequence:int ->
    (string, string) result;
  set_session_name : id:string -> name:string -> (string, string) result;
  append_tool_call :
    id:string -> text:string ->
    calls:(string * string * Yojson.Basic.t) list -> (string, string) result;
  append_tool_call_unlocked :
    id:string -> text:string ->
    calls:(string * string * Yojson.Basic.t) list -> (string, string) result;
  append_tool_call_with_thinking_unlocked :
    id:string -> text:string ->
    calls:(string * string * Yojson.Basic.t) list -> thinking:string option ->
    (string, string) result;
  append_tool_result :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> (string, string) result;
  append_tool_result_unlocked :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> (string, string) result;
  append_tool_result_with_details :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> details:Yojson.Basic.t option -> (string, string) result;
  append_tool_result_with_details_unlocked :
    id:string -> tool_call_id:string -> tool_name:string -> text:string ->
    is_error:bool -> details:Yojson.Basic.t option -> (string, string) result;
  fork : source_id:string -> entry_id:string -> new_id:string -> (string, string) result;
  import_pi : source_path:string -> new_id:string -> (string, string) result;
}

(** Construct a JSONL capability without performing I/O. *)
val jsonl : session_dir:string -> capability

(** Run [f] while holding [capability]'s run lock, preserving its result type.
    A lock error supersedes [f]'s result if the lock implementation invokes
    the callback and still returns an error. *)
val with_capability_run_lock :
  capability -> id:string -> (unit -> ('a, string) result) -> ('a, string) result

val session_path : string -> string -> string

(** Reinitialize process-local mutexes after [Unix.fork] in the child process.
    A child forked while another parent thread held a [Store] mutex would
    otherwise inherit a locked mutex with no owner thread. *)
val reset_locks_after_fork : unit -> unit
val workspace_path : string -> string -> string

val ensure_session_dir : session_dir:string -> (unit, string) result
val valid_id : string -> bool

val create :
  session_dir:string -> id:string -> cwd:string -> (string, string) result

(** Create a subagent child session: same file and workspace creation as
    [create], but the header carries the subagent marker with [parent_id] and
    [depth]. Rejects an invalid session id, an invalid parent id, or a depth
    below 1. *)
val create_subagent :
  session_dir:string -> id:string -> cwd:string -> parent_id:string -> depth:int ->
  (string, string) result

(** As [create_subagent], additionally persisting the effective child execution
    configuration in the session header. *)
val create_subagent_with_config :
  session_dir:string -> id:string -> cwd:string -> parent_id:string -> depth:int ->
  subagent_config:Session.subagent_config -> (string, string) result

(** Validate a resume source without creating a destination. The source must
    be a mutable child session owned by [parent_id], and its non-blocking lock
    must be available. The lock is released before this function returns. *)
val validate_resume_subagent :
  session_dir:string -> parent_id:string -> resume_from:string ->
  (unit, string) result

(** Create a new subagent session seeded with every non-usage entry from
    [resume_from]. The source must be a mutable child session owned by
    [parent_id]. An active source lock, an invalid id, a destination collision,
    or invalid transcript data returns an error without replacing either
    session. *)
val resume_subagent :
  session_dir:string -> id:string -> cwd:string -> parent_id:string -> depth:int ->
  resume_from:string -> (string, string) result

(** As [resume_subagent], with an explicit replacement for the source's persisted
    execution configuration. *)
val resume_subagent_with_config :
  session_dir:string -> id:string -> cwd:string -> parent_id:string -> depth:int ->
  resume_from:string -> subagent_config:Session.subagent_config ->
  (string, string) result

(** Return the validated source child's persisted execution configuration. The
    outer option is absent for legacy headers without that configuration. *)
val resume_subagent_config :
  session_dir:string -> parent_id:string -> resume_from:string ->
  (Session.subagent_config option, string) result

(** Hold the cross-process run lock for [f]. Unlocked mutations must execute
    inside this callback. The lock is non-blocking: if another process holds
    it, returns an error telling the caller to launch a new session. *)
val with_run_lock :
  session_dir:string -> id:string -> (unit -> ('a, string) result) -> ('a, string) result

(** Read and validate the complete session; usage entries remain in raw
    history but are excluded from the active path. *)
val read : session_dir:string -> id:string -> (Session.t, string) result

(** Read and validate only the session header, without parsing later entries. *)
val read_header : session_dir:string -> id:string -> (Session.header, string) result

val append_message :
  session_dir:string -> id:string -> role:string -> text:string -> (string, string) result

val append_message_unlocked :
  session_dir:string -> id:string -> role:string -> text:string -> (string, string) result

val append_message_content_unlocked :
  session_dir:string -> id:string -> role:string -> content:Yojson.Basic.t ->
  (string, string) result

val append_message_with_thinking_unlocked :
  session_dir:string -> id:string -> role:string -> text:string -> thinking:string option ->
  (string, string) result

val append_turn :
  session_dir:string -> id:string -> prompt:string -> reply:string ->
  (string * string, string) result

val append_turn_unlocked :
  session_dir:string -> id:string -> prompt:string -> reply:string ->
  (string * string, string) result

val append_turn_content_unlocked :
  session_dir:string -> id:string -> prompt:Yojson.Basic.t -> reply:string ->
  (string * string, string) result

val append_turn_content_with_thinking_unlocked :
  session_dir:string -> id:string -> prompt:Yojson.Basic.t -> reply:string ->
  thinking:string option -> (string * string, string) result

val append_turn_with_thinking_unlocked :
  session_dir:string -> id:string -> prompt:string -> reply:string ->
  thinking:string option -> (string * string, string) result

val append_usage :
  session_dir:string -> id:string -> model_calls:int -> usage:Model.usage ->
  (string, string) result

val append_usage_unlocked :
  session_dir:string -> id:string -> model_calls:int -> usage:Model.usage ->
  (string, string) result

val append_usage_with_metadata :
  session_dir:string -> id:string -> model_calls:int -> usage:Model.usage ->
  metadata:Model_profile.metadata -> (string, string) result

val append_usage_with_metadata_unlocked :
  session_dir:string -> id:string -> model_calls:int -> usage:Model.usage ->
  metadata:Model_profile.metadata -> (string, string) result

val compact :
  session_dir:string -> id:string -> first_kept_entry_id:string -> summary:string ->
  (string, string) result

val compact_unlocked :
  session_dir:string -> id:string -> first_kept_entry_id:string -> summary:string ->
  (string, string) result

(** Plan and append automatic compaction. [Error Compaction.nothing_to_compact]
    is the no-op result; a compact-all plan uses an empty first-kept id. *)
val compact_auto :
  session_dir:string -> id:string -> keep_user_turns:int -> (string, string) result

val compact_auto_unlocked :
  session_dir:string -> id:string -> keep_user_turns:int -> (string, string) result

(** Plan and append automatic compaction using a caller-provided summary. The
    store finalises the summary with one recovery note; [Error
    Compaction.nothing_to_compact] remains the no-op result. *)
val compact_auto_with_summary :
  session_dir:string -> id:string -> keep_user_turns:int -> summary:string ->
  (string, string) result

val compact_auto_with_summary_unlocked :
  session_dir:string -> id:string -> keep_user_turns:int -> summary:string ->
  (string, string) result

(** Append a rollback marker using the per-append lock. Do not call this under
    [with_run_lock]. *)
val rollback :
  session_dir:string -> id:string -> target_id:string -> (string, string) result

(** Append an edit whose target must be in the selected active context and
    precede the edit. Regular message replacements require string or array
    content; custom messages accept arbitrary non-image JSON. *)
val append_context_edit :
  session_dir:string -> id:string -> target_id:string -> replacement:Yojson.Basic.t ->
  (string, string) result

val append_branch_summary :
  session_dir:string -> id:string -> summary:string -> (string, string) result

(** Append arbitrary non-image JSON for a custom message. *)
val append_custom_message :
  session_dir:string -> id:string -> content:Yojson.Basic.t -> (string, string) result

(** Append a todo entry for session-scoped task tracking. *)
val append_todo :
  session_dir:string -> id:string -> todo_id:string -> text:string ->
  status:string -> sequence:int -> (string, string) result

(** Append a todo entry without acquiring the per-append lock. The caller must
    hold the session run lock. *)
val append_todo_unlocked :
  session_dir:string -> id:string -> todo_id:string -> text:string ->
  status:string -> sequence:int -> (string, string) result

(** Append a session-info record; the name is whitespace-normalized and bounded. *)
val set_session_name :
  session_dir:string -> id:string -> name:string -> (string, string) result

val append_tool_call :
  session_dir:string -> id:string -> text:string ->
  calls:(string * string * Yojson.Basic.t) list -> (string, string) result

val append_tool_call_unlocked :
  session_dir:string -> id:string -> text:string ->
  calls:(string * string * Yojson.Basic.t) list -> (string, string) result

val append_tool_call_with_thinking_unlocked :
  session_dir:string -> id:string -> text:string ->
  calls:(string * string * Yojson.Basic.t) list -> thinking:string option ->
  (string, string) result

val append_tool_result :
  session_dir:string -> id:string -> tool_call_id:string -> tool_name:string -> text:string ->
  is_error:bool -> (string, string) result

val append_tool_result_unlocked :
  session_dir:string -> id:string -> tool_call_id:string -> tool_name:string -> text:string ->
  is_error:bool -> (string, string) result
val append_tool_result_with_details :
  session_dir:string -> id:string -> tool_call_id:string -> tool_name:string -> text:string ->
  is_error:bool -> details:Yojson.Basic.t option -> (string, string) result
val append_tool_result_with_details_unlocked :
  session_dir:string -> id:string -> tool_call_id:string -> tool_name:string -> text:string ->
  is_error:bool -> details:Yojson.Basic.t option -> (string, string) result

val fork :
  session_dir:string -> source_id:string -> entry_id:string -> new_id:string ->
  (string, string) result

val import_pi :
  session_dir:string -> source_path:string -> new_id:string -> (string, string) result
