type options = {
  session_dir : string;
  id : string;
  provider_model : string;
  models_path : string;
  profile : string option;
  thinking : string option;
  show_thinking : bool;
}

type runtime

(** Embeddable client steps used by the event loop and deterministic drivers. *)
val create_runtime : options -> Rpc.connection -> runtime
val state : runtime -> Tui_state.t
val editor : runtime -> Tui_editor.t
val images : runtime -> Tui_images.t
val connection : runtime -> Rpc.connection
val error_eof : runtime -> bool
val server_errors : runtime -> string
val redraw_requested : runtime -> bool
val mark_drawn : runtime -> unit
val stage_images : runtime -> string list -> (unit, string) result
val submit : runtime -> follow_up:bool -> unit
val handle_rpc_record : runtime -> Yojson.Basic.t -> unit
val handle_action : runtime -> (unit -> unit) -> Tui_keys.action -> unit
val cancel_generation : runtime -> unit
val request_switch : runtime -> string -> unit
val request_new : runtime -> unit
val open_resume : runtime -> unit
val read_rpc : runtime -> unit
val read_errors : runtime -> unit

val help_text : string
val require_tty : unit -> (unit, string) result
val run : options -> (unit, string) result
