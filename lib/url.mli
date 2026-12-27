(** Internal URL parsing shared by model, rerank, and web validation. *)

type authority_error =
  | Empty_host_or_userinfo
  | Invalid_port
  | Unterminated_ipv6_host
  | Requires_brackets_around_ipv6_host
  | Trailing_junk_after_ipv6_host

type authority = {
  host : string;
  port : int option;
}

type http_url = {
  scheme : string;
  uri : Uri.t;
  authority : string;
  path : string;
}

(** Parse an exact lowercase HTTP(S) URL and retain its raw authority and path
    for compatibility checks. *)
val parse_http_url : string -> http_url option

(** Validate an authority without accepting the malformed forms that Uri
    normalises into a path. *)
val parse_authority :
  empty_host_first:bool -> uri:Uri.t -> string ->
  (authority, authority_error) result

val authority_error_message : label:string -> authority_error -> string
val valid_port : string -> bool
val valid_http_scheme : string -> bool
