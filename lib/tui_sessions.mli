type info = {
  id : string;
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

val list : string -> (info list, string) result
val fresh_id : string -> (string, string) result
val create : session_dir:string -> id:string -> (unit, string) result
val selector : ?current:string -> height:int -> info list -> selector
val move : height:int -> int -> selector -> selector
val selected : selector -> info option
val visible : selector -> info list
val switch_plan : active:bool -> switch_plan
val reconnect :
  open_connection:(id:string -> ('a, string) result) ->
  close_connection:('a -> (unit, string) result) ->
  current:'a -> target_id:string -> (('a * string), string) result
