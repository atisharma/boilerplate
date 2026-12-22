let parse_octet value =
  if value = "" then None
  else
    let rec loop index octet =
      if index = String.length value then Some octet
      else
        match value.[index] with
        | '0'..'9' ->
          let digit = Char.code value.[index] - Char.code '0' in
          let next = (octet * 10) + digit in
          if next <= 255 then loop (index + 1) next else None
        | _ -> None
    in
    loop 0 0

let ipv4_octets address =
  match String.split_on_char '.' address with
  | [a; b; c; d] -> (
    match parse_octet a, parse_octet b, parse_octet c, parse_octet d with
    | Some a, Some b, Some c, Some d -> Some [a; b; c; d]
    | _ -> None)
  | _ -> None

(* IPv4 loopback and RFC1918 addresses, plus the IPv6 loopback literal.
   The older name is retained as an alias for existing callers. *)
let is_loopback_or_rfc1918 address =
  if address = "::1" then true
  else
    match ipv4_octets address with
    | Some [127; _; _; _] -> true
    | Some [10; _; _; _] -> true
    | Some [172; second; _; _] when second >= 16 && second <= 31 -> true
    | Some [192; 168; _; _] -> true
    | _ -> false

let is_loopback_or_private = is_loopback_or_rfc1918

(* Public IPv4 addresses only. Fetch targets must resolve only to
   these; private, loopback, link-local, CGNAT, multicast, reserved,
   documentation, and IANA special-purpose ranges are all excluded. *)
let is_public_ipv4 address =
  match ipv4_octets address with
  | Some [0; _; _; _] | Some [10; _; _; _] | Some [127; _; _; _]
  | Some [169; 254; _; _] | Some [192; 168; _; _] -> false
  | Some [100; second; _; _] when second >= 64 && second <= 127 -> false
  | Some [172; second; _; _] when second >= 16 && second <= 31 -> false
  | Some [192; 0; 0; _] | Some [192; 0; 2; _]
  | Some [192; 31; 196; _] | Some [192; 52; 193; _]
  | Some [192; 88; 99; _] | Some [192; 175; 48; _]
  | Some [192; 12; 109; _] | Some [198; 51; 100; _]
  | Some [203; 0; 113; _] -> false
  | Some [198; 18; _; _] | Some [198; 19; _; _] -> false
  | Some [first; _; _; _] when first >= 224 -> false
  | Some _ -> true
  | None -> false

let resolve ~ipv4_only ~kind host =
  try
    let infos = Unix.getaddrinfo host "0" [] in
    let addresses =
      List.filter_map
        (fun info ->
          match info.Unix.ai_addr with
          | Unix.ADDR_INET (address, _) ->
            let text = Unix.string_of_inet_addr address in
            if ipv4_only && ipv4_octets text = None then None else Some text
          | Unix.ADDR_UNIX _ -> None)
        infos
    in
    if addresses = [] then
      if ipv4_only then Error (kind ^ " host did not resolve to an IPv4 address")
      else Error (kind ^ " host did not resolve to an IP address")
    else Ok addresses
  with Unix.Unix_error (error, _, _) ->
    Error (kind ^ " host could not be resolved: " ^ Unix.error_message error)

let resolve_addresses ~kind host = resolve ~ipv4_only:false ~kind host

let resolve_ipv4_addresses ~kind host = resolve ~ipv4_only:true ~kind host
