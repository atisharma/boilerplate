type t = Off | Loopback | Lan | Public | All

let normalize value = String.lowercase_ascii (String.trim value)

let parse value =
  match normalize value with
  | "" | "off" | "false" | "0" | "no" -> Ok Off
  | "on" | "true" | "1" | "yes" | "all" -> Ok All
  | "loopback" | "loop" -> Ok Loopback
  | "lan" | "private" -> Ok Lan
  | "public" | "internet" -> Ok Public
  | other ->
    Error
      (Printf.sprintf
         "invalid network policy %S: expected off, loopback, lan, public, or all"
         other)

let of_env () =
  match Sys.getenv_opt "BOILERPLATE_SANDBOX_NETWORK" with
  | None -> Ok Off
  | Some value -> parse value

let to_string = function
  | Off -> "off"
  | Loopback -> "loopback"
  | Lan -> "lan"
  | Public -> "public"
  | All -> "all"

let description = function
  | Off -> "off (isolated namespace loopback only; no external network)"
  | Loopback ->
    "loopback (host loopback through the filtered sandbox network; no LAN or public network)"
  | Lan ->
    "lan (loopback and private LAN IPv4 ranges; no public IPv4 network)"
  | Public ->
    "public (loopback and public IPv4; private/LAN IPv4 ranges blocked)"
  | All -> "all (unrestricted host network access)"

let json policy =
  `Assoc
    [ "mode", `String (to_string policy);
      "description", `String (description policy);
      "credentialsGranted", `Bool false ]
