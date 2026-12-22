type header = {
  raw : Jsonl.value;
  id : string;
  version : int;
  cwd : string option;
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
}

val parse_values : Jsonl.value list -> (t, string) result
val read_file : string -> (t, string) result
val active_path : t -> (entry list, string) result
val selected_context : entry list -> (entry list, string) result
val context_entries : t -> (entry list, string) result
val path_to : t -> string -> (entry list, string) result
val raw_line : entry -> string
val json : entry -> Yojson.Basic.t
val header_id : t -> string
val cwd : t -> string option
val header_version : t -> int
val header_json :
  id:string -> cwd:string -> timestamp:string -> ?parent_session:string ->
  ?project_dir:string -> ?project_read_only:bool -> unit -> Yojson.Basic.t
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
val context_edit_json :
  id:string -> parent_id:string option -> timestamp:string -> target_id:string ->
  replacement:Yojson.Basic.t -> Yojson.Basic.t
val branch_summary_json :
  id:string -> parent_id:string option -> timestamp:string -> summary:string -> Yojson.Basic.t
val custom_message_json :
  id:string -> parent_id:string option -> timestamp:string -> content:Yojson.Basic.t ->
  Yojson.Basic.t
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
