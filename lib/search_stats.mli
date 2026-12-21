type attempt = {
  engine : string;
  outcome : string;
  results : int;
  ms : int;
}

val record_attempt : engine:string -> outcome:string -> results:int -> ms:int -> unit
val record_search :
  mode:string -> ok:bool -> winner:string option -> results:int -> attempts:attempt list -> unit
