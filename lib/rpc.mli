val read_all : in_channel -> string

type connection

type nonblocking_read = [ `Line of string | `Eof | `Would_block ]
type error_read = [ `Data of string | `Eof | `Would_block ]

val open_connection :
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  (connection, string) result
val open_connection_with_options :
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  profile:string option -> thinking:string option -> (connection, string) result

val send_request : connection -> Yojson.Basic.t -> (unit, string) result
val read_line : connection -> (string option, string) result

(** Descriptor and single-read operations for event loops. The nonblocking
    functions temporarily set and then restore the descriptor's blocking mode,
    perform at most one operating-system read, and return [Would_block] when no
    data is ready. Do not mix them with [read_line] on the same connection. *)
val output_fd : connection -> Unix.file_descr
val error_fd : connection -> Unix.file_descr
val read_line_nonblocking : connection -> (nonblocking_read, string) result
val read_error_nonblocking : connection -> (error_read, string) result
val interrupt_connection : connection -> (unit, string) result
val close_input : connection -> (unit, string) result

val close_connection : connection -> (unit, string) result

val tool_result_event :
  ?summary:string -> string -> string -> Yojson.Basic.t option -> Yojson.Basic.t
val thinking_update_event : string -> Yojson.Basic.t
val context_compacted_event :
  entry_id:string -> keep_user_turns:int -> before_messages:int -> after_messages:int ->
  Yojson.Basic.t
val serve :
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  (unit, string) result
val serve_with_options :
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  profile:string option -> thinking:string option -> (unit, string) result
val serve_with_options_and_system_prompt :
  system_prompt:string -> session_dir:string -> id:string -> provider_model:string ->
  models_path:string -> profile:string option -> thinking:string option ->
  (unit, string) result
val serve_with_system_prompt :
  system_prompt:string ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  (unit, string) result
val client :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result

val client_with_callback :
  on_line:(string -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result
val client_with_callback_and_options :
  on_line:(string -> unit) -> session_dir:string -> id:string -> provider_model:string ->
  models_path:string -> profile:string option -> thinking:string option -> prompt:string ->
  (string, string) result
