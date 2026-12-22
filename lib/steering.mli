(** Memory-only steering and follow-up queues. Callers synchronize access to a
    queue value; this module owns ordering, bounds, and final-drain transitions. *)

type message = {
  message : string;
  content : Yojson.Basic.t;
}

type kind = Steering | Follow_up

type t

val max_pending_queue : int
val create : accepting:bool -> t
val accepting : t -> bool
val set_accepting : t -> bool -> unit
val snapshot : t -> int * int
val pending_contents : t -> Yojson.Basic.t list

(** [enqueue] checks acceptance and capacity before invoking [commit]. The
    queue changes only after [commit] succeeds. Exceptions from [commit]
    propagate without changing the queue. *)
val enqueue :
  t -> kind -> message -> (unit -> (unit, string) result) ->
  (unit, string) result

(** Clear both queues and return their text in FIFO order per queue. *)
val clear : t -> string list * string list

(** Drain selected queued content. [final_turn] inspects without delivery and
    closes acceptance; a true result means another model turn is required.
    Otherwise selected content is appended in order and removed only after
    success. A non-final drain with [include_follow_up] true and no selected
    content is the final empty drain: it also closes acceptance so a late
    message cannot be stranded during settlement. *)
val drain :
  t -> include_follow_up:bool -> final_turn:bool ->
  append:(Yojson.Basic.t -> (unit, string) result) ->
  unit -> (bool, string) result
