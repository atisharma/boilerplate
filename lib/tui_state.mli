(** Transcript, queue, and request-state handling for the full-screen client. *)

type entry_kind =
  | User
  | Assistant
  | Tool_result
  | Thinking
  | Error
  | Notice
  | Session_notice

type entry = {
  kind : entry_kind;
  mutable text : string;
  mutable streaming : bool;
  mutable has_delta : bool;
  started_at : float option;
}

type t = {
  mutable entries_rev : entry list;
  mutable active_tool_calls : (string * entry) list;
  mutable session_id : string;
  mutable session_name : string option;
  mutable project_dir : string option;
  mutable git_branch : string option;
  mutable active : bool;
  mutable streaming : bool;
  mutable active_subagents : int;
  mutable todo_count : int;
  mutable show_thinking : bool;
  mutable wrap : bool;
  mutable model : string;
  mutable profile : string option;
  mutable thinking : string;
  mutable total_tokens : int option;
  mutable prompt_tokens : int option;
  mutable completion_tokens : int option;
  mutable context_messages : int option;
  mutable context_tokens : int option;
  mutable context_window : int option;
  mutable cache_hit_rate : float option;
  mutable cost : float option;
  mutable pending_steer : int;
  mutable pending_follow_up : int;
  mutable pending_steer_unacked : int;
  mutable pending_follow_up_unacked : int;
  mutable pending_steer_accepted : int;
  mutable pending_follow_up_accepted : int;
  mutable pending_clear : int;
  mutable pending_total : int option;
  mutable queued_text : string option;
  mutable revision : int;
}

type command =
  | State
  | Cost
  | Subagents
  | Todo
  | Messages
  | Compact of int option
  | Thinking of bool
  | Wrap of bool option
  | Theme of Terminal_style.theme option
  | Image_list
  | Image_clear
  | Image_add of string list
  | Scratchpad
  | New
  | Resume
  | Fork of string option * string option
  | Rollback of string option
  | Name of string option
  | Help
  | Quit
  | Invalid of string

val create : session_id:string -> show_thinking:bool -> t
val entries : t -> entry list

(** [user_messages] returns the current session's user entries in chronological
    order. *)
val user_messages : t -> string list
val visible_entries : t -> entry list
val add_entry : t -> entry_kind -> string -> unit
val add_notice : t -> string -> unit

(** Add a session-switch notice that survives transcript reloads. *)
val add_session_notice : t -> string -> unit
val add_error : t -> string -> unit
val reset_for_session : t -> session_id:string -> unit
val toggle_thinking : t -> unit
val note_steer_submission : t -> unit
val note_follow_up_submission : t -> unit

(** [handle_record] applies one RPC event or response to the client state. *)
val handle_record : t -> Yojson.Basic.t -> unit

(** [prompt_request] includes staged images when the buffer is non-empty. *)
val prompt_request :
  streaming_behavior:string option -> id:string -> message:string -> images:Tui_images.t ->
  Yojson.Basic.t

(** [steer_request] includes staged images when the buffer is non-empty. *)
val steer_request : id:string -> message:string -> images:Tui_images.t -> Yojson.Basic.t

(** [follow_up_request] includes staged images when the buffer is non-empty. *)
val follow_up_request :
  id:string -> message:string -> images:Tui_images.t -> Yojson.Basic.t
val clear_queue_request : id:string -> Yojson.Basic.t
val get_state_request : id:string -> Yojson.Basic.t
val get_cost_request : id:string -> Yojson.Basic.t
val get_subagents_request : id:string -> Yojson.Basic.t
val set_name_request : id:string -> name:string -> Yojson.Basic.t
val get_messages_request : id:string -> Yojson.Basic.t
val compact_request : id:string -> keep_user_turns:int option -> Yojson.Basic.t
val rollback_request : id:string -> target_id:string -> Yojson.Basic.t

(** Extract text strings from JSON message content (plain string or text blocks). *)
val content_texts : Yojson.Basic.t -> string list

(** [parse_slash] parses one TUI slash command. *)
val parse_slash : string -> command
val split_words : string -> string list
