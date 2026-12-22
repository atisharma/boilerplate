(** Best-effort JSONL records for search attempts and aggregate searches.
    Search_store.ensure_directory failures and all write errors are swallowed;
    O_APPEND is used without cross-process locking. *)

(** One provider attempt and its result count and duration. *)
type attempt = {
  engine : string;
  outcome : string;
  results : int;
  ms : int;
}

(** Append one timestamped provider attempt. *)
val record_attempt : engine:string -> outcome:string -> results:int -> ms:int -> unit

(** Append one search record with attempts in the supplied order. *)
val record_search :
  mode:string -> ok:bool -> winner:string option -> results:int -> attempts:attempt list -> unit
