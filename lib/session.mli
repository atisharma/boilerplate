(** Parsed JSONL session history and its active/context projections. Parsing
    validates the header, entry ids, parent graph, and reference shapes;
    version 1 retains its file-order compatibility rules. *)

type subagent = { parent_id : string; depth : int }

type subagent_config = {
  agent : string option;
  allowed_tools : string list option;
  profile : string option;
  thinking : string option;
}

type header = {
  raw : Jsonl.value;
  id : string;
  version : int;
  cwd : string option;
  network : string option;
  subagent : subagent option;
  subagent_config : subagent_config option;
}

type entry = {
  raw : Jsonl.value;
  id : string option;
  parent_id : string option;
  kind : string;
}

type t = {
  header : header;
  entries : entry list;
  hidden_unicode : Hidden_unicode.report;
}

val parse_values :
  ?hidden_unicode:Hidden_unicode.report -> Jsonl.value list -> (t, string) result
val read_file : string -> (t, string) result

(** Read and validate only the session header, without parsing later entries. *)
val read_header : string -> (header, string) result

(** Return the active ancestor chain, excluding usage entries. Version 1 uses
    file order. Versions 2 and 3 use file-order leaf selection; a rollback
    marker resets the leaf to its target and enables rollback-active mode,
    where only children of the current leaf advance and other non-rollback
    entries are ignored. *)
val active_path : t -> (entry list, string) result

(** Select the context after the latest compaction. The compaction entry is
    retained first. A first-kept id that is nonempty and different from the
    compaction id also retains that earlier range, with persisted system
    messages removed from the retained range. Entries after the compaction
    remain in order. *)
val selected_context : entry list -> (entry list, string) result

(** Project the active path and apply edits only within the selected context.
    Edits are ordered, the last edit for a target wins, and each target must be
    present in that selected context and precede its edit. *)
val context_entries : t -> (entry list, string) result

(** Return the raw ancestor chain through [id], including usage entries when
    present; version 1 returns the file-order prefix. *)
val path_to : t -> string -> (entry list, string) result
val raw_line : entry -> string
val json : entry -> Yojson.Basic.t
val normalize_name : string -> string
val explicit_name : t -> (string option, string) result
val display_name : t -> (string option, string) result
val header_id : t -> string
val cwd : t -> string option

(** Optional effective network policy recorded in a version-3 header. *)
val network : t -> string option
val header_version : t -> int

(** Optional subagent marker recorded in a session header for child sessions. *)
val subagent : t -> subagent option

(** Effective execution configuration persisted for a child session. [None]
    means that the header predates configuration persistence. *)
val subagent_config : t -> subagent_config option
val header_json :
  id:string -> cwd:string -> timestamp:string -> ?parent_session:string ->
  ?project_dir:string -> ?project_read_only:bool -> ?network:string ->
  ?subagent:subagent -> ?subagent_config:subagent_config -> unit -> Yojson.Basic.t
val message_json :
  id:string -> parent_id:string option -> timestamp:string -> role:string -> text:string ->
  message_timestamp:int -> Yojson.Basic.t
val message_json_with_thinking :
  thinking:string option -> id:string -> parent_id:string option -> timestamp:string ->
  role:string -> text:string -> message_timestamp:int -> Yojson.Basic.t
val message_content_json :
  id:string -> parent_id:string option -> timestamp:string -> role:string ->
  content:Yojson.Basic.t -> message_timestamp:int -> Yojson.Basic.t
val message_content_json_with_thinking :
  thinking:string option -> id:string -> parent_id:string option -> timestamp:string ->
  role:string -> content:Yojson.Basic.t -> message_timestamp:int -> Yojson.Basic.t
val compaction_json :
  id:string -> parent_id:string option -> timestamp:string -> summary:string ->
  first_kept_entry_id:string -> Yojson.Basic.t
val rollback_json :
  id:string -> parent_id:string option -> timestamp:string -> target_id:string -> Yojson.Basic.t

(** Build a session-info record carrying a normalized display name. *)
val session_info_json :
  id:string -> parent_id:string option -> timestamp:string -> name:string ->
  Yojson.Basic.t

(** Build a context-edit record. [replacement] is null for deletion or an
    object containing [content]; projection applies the latest selected edit.
    Assistant and tool-result string replacements become text blocks only at
    projection, and stale reasoning fields are removed with the replacement. *)
val context_edit_json :
  id:string -> parent_id:string option -> timestamp:string -> target_id:string ->
  replacement:Yojson.Basic.t -> Yojson.Basic.t
val branch_summary_json :
  id:string -> parent_id:string option -> timestamp:string -> summary:string -> Yojson.Basic.t

(** Build a custom-message record containing arbitrary non-image JSON. *)
val custom_message_json :
  id:string -> parent_id:string option -> timestamp:string -> content:Yojson.Basic.t ->
  Yojson.Basic.t
val todo_json :
  id:string -> parent_id:string option -> timestamp:string -> todo_id:string ->
  text:string -> status:string -> sequence:int -> Yojson.Basic.t
val usage_json :
  id:string -> parent_id:string option -> timestamp:string -> model_calls:int ->
  usage:Yojson.Basic.t -> Yojson.Basic.t
val usage_json_with_metadata :
  metadata:Model_profile.metadata -> id:string -> parent_id:string option ->
  timestamp:string -> model_calls:int -> usage:Yojson.Basic.t -> Yojson.Basic.t
val tool_call_message_json :
  id:string -> parent_id:string option -> timestamp:string -> text:string ->
  calls:(string * string * Yojson.Basic.t) list -> message_timestamp:int -> Yojson.Basic.t
val tool_call_message_json_with_thinking :
  thinking:string option -> id:string -> parent_id:string option -> timestamp:string ->
  text:string -> calls:(string * string * Yojson.Basic.t) list -> message_timestamp:int ->
  Yojson.Basic.t
val tool_result_json :
  id:string -> parent_id:string option -> timestamp:string -> tool_call_id:string ->
  tool_name:string -> text:string -> is_error:bool -> message_timestamp:int ->
  details:Yojson.Basic.t option -> Yojson.Basic.t
