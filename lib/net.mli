(** IP address parsing, classification, and resolution. *)

(** Parse exactly four decimal octets in the range 0..255. *)
val ipv4_octets : string -> int list option

(** True for IPv4 loopback and RFC1918 addresses and for IPv6 loopback.
    Other private or special-purpose addresses return false. *)
val is_loopback_or_rfc1918 : string -> bool

(** Compatibility alias for [is_loopback_or_rfc1918]. The legacy name does
    not include every private or special-purpose network. *)
val is_loopback_or_private : string -> bool

(** True only for public IPv4 addresses. IANA special-purpose, private,
    loopback, link-local, CGNAT, multicast, reserved, and documentation
    ranges are excluded. *)
val is_public_ipv4 : string -> bool

(** Resolve all IP addresses returned by the system resolver, including
    IPv6. An empty result is an error. *)
val resolve_addresses : kind:string -> string -> (string list, string) result

(** Resolve only IPv4 addresses. A host with only IPv6 or non-IP results
    returns a distinct no-IPv4 error. *)
val resolve_ipv4_addresses : kind:string -> string -> (string list, string) result
