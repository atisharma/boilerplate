(** Pure named profiles, bundles, and ordered configuration patches. *)

type assignment = string * string
type patch = assignment list

type definition =
  | Profile of {
      name : string;
      patch : patch;
    }
  | Bundle of {
      name : string;
      members : string list;
    }

type source =
  | Base
  | Definition of string

type entry = {
  key : string;
  value : string;
  source : source;
}

type resolved = entry list
type t

val create : unit -> t

(** Add a definition to an immutable registry. Names share one namespace.
    Names and profile patch keys are validated at definition time. Duplicate
    names and differing values for repeated keys within one profile return an
    error without echoing values; identical repeated assignments are allowed. *)
val define : t -> definition -> (t, string) result

val has : t -> string -> bool
val lookup : t -> string -> definition option
val names : t -> string list

(** Resolve base assignments and selected definitions in depth-first order.
    Identical values retain their first source; differing profile assignments
    replace base entries, while differing values from separate definitions
    return an error naming keys and definitions without echoing values. The
    returned entries are unique and sorted by key with [String.compare]. *)
val resolve :
  t -> base:patch -> select:string list -> (resolved, string) result

val get : resolved -> string -> string option

(** Sorted, unique key/value pairs without provenance; duplicate input keys
    keep the first value. *)
val to_environment : resolved -> patch
