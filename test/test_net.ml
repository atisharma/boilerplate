module Net = Ocaml_agent.Net

let test_ipv4_octets () =
  assert (Net.ipv4_octets "192.168.0.1" = Some [192; 168; 0; 1]);
  assert (Net.ipv4_octets "256.0.0.1" = None);
  assert (Net.ipv4_octets "1.2.3" = None);
  assert (Net.ipv4_octets "1.2.3.4.5" = None);
  assert (Net.ipv4_octets "a.b.c.d" = None)

let test_loopback_or_private () =
  List.iter
    (fun address -> assert (Net.is_loopback_or_private address))
    ["::1"; "127.0.0.1"; "127.255.255.255"; "10.0.0.1"; "10.255.255.255";
     "172.16.0.1"; "172.31.255.255"; "192.168.1.1"];
  List.iter
    (fun address -> assert (not (Net.is_loopback_or_private address)))
    ["::2"; "8.8.8.8"; "172.32.0.1"; "172.15.0.1"; "192.169.0.1"; "11.0.0.1";
     "not-an-ip"]

let test_public_ipv4 () =
  List.iter (fun address -> assert (Net.is_public_ipv4 address))
    ["8.8.8.8"; "93.184.216.34"; "172.32.0.1"; "100.128.0.1"];
  List.iter
    (fun address -> assert (not (Net.is_public_ipv4 address)))
    ["0.1.2.3"; "10.0.0.1"; "127.0.0.1"; "169.254.1.1"; "192.168.0.1";
     "224.0.0.1"; "240.0.0.1"; "100.64.0.1"; "100.127.255.255";
     "172.16.0.1"; "172.31.255.255"; "192.0.2.1"; "198.51.100.1";
     "203.0.113.1"; "::1"; "not-an-ip"]

let () =
  test_ipv4_octets ();
  test_loopback_or_private ();
  test_public_ipv4 ();
  print_endline "test_net: ok"
