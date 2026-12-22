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
  rollback : id:string -> target_id:string -> (string, string) result;
  append_context_edit :
    id:string -> target_id:string -> replacement:Yojson.Basic.t -> (string, string) result;
  append_branch_summary : id:string -> summary:string -> (string, string) result;
  append_custom_message : id:string -> content:Yojson.Basic.t -> (string, string) result;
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

val jsonl : session_dir:string -> capability

(** Run [f] while holding [capability]'s run lock, preserving its result type.
    A lock error supersedes [f]'s result if the lock implementation invokes
    the callback and still returns an error. *)
val with_capability_run_lock :
  capability -> id:string -> (unit -> ('a, string) result) -> ('a, string) result

val session_path : string -> string -> string
val workspace_path : string -> string -> string

val ensure_session_dir : session_dir:string -> (unit, string) result
val valid_id : string -> bool

val create :
  session_dir:string -> id:string -> cwd:string -> (string, string) result

val with_run_lock :
  session_dir:string -> id:string -> (unit -> ('a, string) result) -> ('a, string) result

val read : session_dir:string -> id:string -> (Session.t, string) result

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

val compact_auto :
  session_dir:string -> id:string -> keep_user_turns:int -> (string, string) result

val compact_auto_unlocked :
  session_dir:string -> id:string -> keep_user_turns:int -> (string, string) result

val rollback :
  session_dir:string -> id:string -> target_id:string -> (string, string) result

val append_context_edit :
  session_dir:string -> id:string -> target_id:string -> replacement:Yojson.Basic.t ->
  (string, string) result

val append_branch_summary :
  session_dir:string -> id:string -> summary:string -> (string, string) result

val append_custom_message :
  session_dir:string -> id:string -> content:Yojson.Basic.t -> (string, string) result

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
