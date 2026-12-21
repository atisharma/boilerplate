type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

val status_error : int -> string -> string
val rank_with_python : query:string -> result list -> (result list, string) Stdlib.result
