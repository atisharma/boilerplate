(** Full-screen RPC client state and deterministic event-loop operations. *)

type options = {
  session_dir : string;
  id : string;
  provider_model : string;
  models_path : string;
  profile : string option;
  thinking : string option;
  show_thinking : bool;
  resume : bool;
}

type runtime

(** Embeddable client steps used by the event loop and deterministic drivers.
    Direct callers of [create_runtime] must validate [BOILERPLATE_COLOR]
    themselves; the CLI validates it before startup. *)
val create_runtime : options -> Rpc.connection -> runtime
val state : runtime -> Tui_state.t
val theme : runtime -> Terminal_style.theme
val editor : runtime -> Tui_editor.t
val images : runtime -> Tui_images.t
val connection : runtime -> Rpc.connection
val error_eof : runtime -> bool
val server_errors : runtime -> string

(** [redraw_requested runtime] reports whether the next event-loop step must draw. *)
val redraw_requested : runtime -> bool

(** [mark_drawn runtime] acknowledges the most recent draw. *)
val mark_drawn : runtime -> unit
val stage_images : runtime -> string list -> (unit, string) result
val submit : runtime -> follow_up:bool -> unit
val handle_rpc_record : runtime -> Yojson.Basic.t -> unit
val handle_action : runtime -> (unit -> unit) -> Tui_keys.action -> unit

(** [handle_actions runtime redraw actions] handles a burst of actions,
    coalescing paste inserts into one editor update; see [handle_action]
    for the single-action form used by deterministic drivers. *)
val handle_actions : runtime -> (unit -> unit) -> Tui_keys.action list -> unit
val cancel_generation : runtime -> unit
val request_switch : runtime -> string -> unit
val request_new : runtime -> unit
val open_resume : runtime -> unit
val read_rpc : runtime -> unit
val read_errors : runtime -> unit

val help_text : string

(** [spinner_step] returns the next frame, whether an active generation
    requires a redraw, and the next deadline. The frame advances only when
    [now] reaches [deadline]; inactive generations reset to frame zero and
    deadline zero. *)
val spinner_step :
  now:float -> deadline:float -> active:bool -> frame:int -> int * bool * float

(** [require_tty ()] checks both terminal input and output. *)
val require_tty : unit -> (unit, string) result

(** [run options] runs the full-screen client until it exits or fails. *)
val run : options -> (unit, string) result
