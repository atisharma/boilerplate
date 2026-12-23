(** Sandbox-visible runtime status shared by state, RPC, and prompts. *)

type t

(** Build a total status snapshot. Configuration and filesystem errors are
    represented in the snapshot rather than raised. [session_dir] enables the
    same session overlap checks used by sandbox execution. [session_network]
    is the optional network value recorded in the session header. *)
val status :
  ?session_dir:string -> ?session_network:string -> unit -> t

(** JSON fields suitable for additive state and RPC responses. *)
val json : t -> Yojson.Basic.t
val fields : t -> (string * Yojson.Basic.t) list

(** Compact model-facing environment section. *)
val environment_section : t -> string
