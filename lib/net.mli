val ipv4_octets : string -> int list option

val is_loopback_or_private : string -> bool
val is_public_ipv4 : string -> bool

val resolve_addresses : kind:string -> string -> (string list, string) result
