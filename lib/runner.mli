val run :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result

val run_with_capability :
  capability:Model.capability -> session_dir:string -> id:string -> prompt:string ->
  (string, string) result

val run_tools :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result
type detailed_run = Agent_loop.detailed_run = {
  reply : string option;
  tool_results : (string * string * Yojson.Basic.t option) list;
  error : string option;
}

val run_tools_with_callback :
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_with_capability_and_callback :
  capability:Model.capability ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_with_capabilities_and_callback :
  model_capability:Model.capability ->
  tools:Tools.capability ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_detailed :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result
