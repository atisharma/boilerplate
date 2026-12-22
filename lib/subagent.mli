(* The task list is positional so callers can omit optional capability arguments. *)
val execute_detailed :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output * Yojson.Basic.t, string) result

val execute_detailed_with_options :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  profile:string option -> thinking:string option ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output * Yojson.Basic.t, string) result

val execute_with_options :
  profile:string option -> thinking:string option -> session_dir:string -> parent_id:string ->
  provider_model:string -> models_path:string -> tasks:string list ->
  (Tool.output, string) result

val execute :
  ?tools:string list ->
  ?tool_capability:Agent_loop.tool_capability ->
  ?timeout_seconds:int ->
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  string list -> (Tool.output, string) result
