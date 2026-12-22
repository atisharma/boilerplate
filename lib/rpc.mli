val read_all : in_channel -> string
val tool_result_event :
  string -> string -> Yojson.Basic.t option -> Yojson.Basic.t
val serve :
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  (unit, string) result
val client :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result

val client_with_callback :
  on_line:(string -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result
