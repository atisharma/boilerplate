(** Persistent typed service definitions and dependency-ordered activation. *)

(** A named service factory and the names of its dependencies. *)
type 'a definition = {
  name : string;
  depends_on : string list;
  create : unit -> 'a;
}

(** An immutable service registry and its activated values. *)
type t

(** Create an empty service registry. *)
val create : unit -> t

(** Register a definition, rejecting empty or duplicate service names. *)
val define : t -> 'a definition -> (t, string) result

(** Return whether a service with [name] is registered. *)
val has_definition : t -> string -> bool

(** Return whether a service with [name] has been activated. *)
val is_active : t -> string -> bool

(** Return active service names in activation order. *)
val activated : t -> string list

(** Return the value for an activated [definition], or [None] when it is
    not active. Pass the same definition value used for registration. *)
val get : t -> 'a definition -> 'a option

(** Activate registered services in dependency order, reusing active values.
    Missing dependencies, dependency cycles, and factory failures return
    errors. *)
val activate : t -> (t, string) result
