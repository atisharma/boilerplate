type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

val status_error : int -> string -> string

(** Rank deduplicated results through the configured HTTP endpoint, or through
    the existing Python cross-encoder when no endpoint is configured. *)
val rank : query:string -> result list -> (result list, string) Stdlib.result

(** Legacy Python-only entry point, retained for fallback compatibility. *)
val rank_with_python : query:string -> result list -> (result list, string) Stdlib.result
