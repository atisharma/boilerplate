(** Session-scoped sandbox network policy. *)

type t = Off | Loopback | Lan | Public | All

(** Parse a configured mode. Empty, false, 0, and no map to [Off]; true, 1,
    yes, and all map to [All]; loopback/loop and private/lan map to their
    canonical modes. Invalid values fail explicitly. *)
val parse : string -> (t, string) result

(** Read [BOILERPLATE_SANDBOX_NETWORK], defaulting to [Off] when unset. *)
val of_env : unit -> (t, string) result

val to_string : t -> string

(** Human-readable policy description, including what is not granted. *)
val description : t -> string

(** State metadata; never injects credentials or filesystem mounts. *)
val json : t -> Yojson.Basic.t
