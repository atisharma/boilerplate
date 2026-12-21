type 'a definition = {
  name : string;
  depends_on : string list;
  create : unit -> 'a;
}

type t

val create : unit -> t
val define : t -> 'a definition -> (t, string) result
val has_definition : t -> string -> bool
val is_active : t -> string -> bool
val activated : t -> string list
val get : t -> 'a definition -> 'a option
val activate : t -> (t, string) result
