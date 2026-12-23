(** Local session discovery, resume selectors, and RPC reconnection. *)

type info = {
  id : string;
  name : string option;
  cwd : string option;
  readable : bool;
  detail : string;
}

type selector = {
  items : info array;
  selected : int;
  top : int;
  height : int;
}

type switch_plan = Immediate_switch | Switch_after_settlement

(** [list] returns readable session metadata and per-session read errors. *)
val list : string -> (info list, string) result

(** [fresh_id] chooses an unused session id. *)
val fresh_id : string -> (string, string) result
val create : session_dir:string -> id:string -> (unit, string) result
val selector : ?current:string -> height:int -> info list -> selector
val move : height:int -> int -> selector -> selector
val selected : selector -> info option

(** [visible] returns the selector rows in the current viewport. *)
val visible : selector -> info list
val switch_plan : active:bool -> switch_plan

(** [reconnect] opens the target before closing the current connection. *)
val reconnect :
  open_connection:(id:string -> ('a, string) result) ->
  close_connection:('a -> (unit, string) result) ->
  current:'a -> target_id:string -> (('a * string), string) result
