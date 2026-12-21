let parse_octet value =
  match int_of_string_opt value with
  | Some octet when octet >= 0 && octet <= 255 -> Some octet
  | _ -> None

let ipv4_octets address =
  match String.split_on_char '.' address with
  | [a; b; c; d] -> (
    match parse_octet a, parse_octet b, parse_octet c, parse_octet d with
    | Some a, Some b, Some c, Some d -> Some [a; b; c; d]
    | _ -> None)
  | _ -> None

(* Loopback or private-network addresses. Model endpoints must resolve
   only to these. IPv6 loopback arrives as the string "::1" because this
   unix build reports every resolved address through ADDR_INET. *)
let is_loopback_or_private address =
  if address = "::1" then true
  else
    match ipv4_octets address with
    | Some [127; _; _; _] -> true
    | Some [10; _; _; _] -> true
    | Some [172; second; _; _] when second >= 16 && second <= 31 -> true
    | Some [192; 168; _; _] -> true
    | _ -> false

(* Public IPv4 addresses only. Fetch targets must resolve only to
   these; private, loopback, link-local, CGNAT, multicast, reserved,
   and documentation ranges are all excluded. *)
let is_public_ipv4 address =
  match ipv4_octets address with
  | Some [0; _; _; _] | Some [10; _; _; _] | Some [127; _; _; _]
  | Some [169; 254; _; _] | Some [192; 168; _; _]
  | Some [224; _; _; _] | Some [240; _; _; _] -> false
  | Some [100; second; _; _] when second >= 64 && second <= 127 -> false
  | Some [172; second; _; _] when second >= 16 && second <= 31 -> false
  | Some [192; 0; 2; _] | Some [198; 51; 100; _] | Some [203; 0; 113; _] -> false
  | Some _ -> true
  | None -> false

let resolve_addresses ~kind host =
  try
    let infos = Unix.getaddrinfo host "0" [] in
    let addresses =
      List.filter_map
        (fun info ->
          match info.Unix.ai_addr with
          | Unix.ADDR_INET (address, _) -> Some (Unix.string_of_inet_addr address)
          | Unix.ADDR_UNIX _ -> None)
        infos
    in
    if addresses = [] then Error (kind ^ " host did not resolve to an IP address")
    else Ok addresses
  with Unix.Unix_error (error, _, _) ->
    Error (kind ^ " host could not be resolved: " ^ Unix.error_message error)
