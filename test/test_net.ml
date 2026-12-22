module Net = Ocaml_agent.Net

let test_ipv4_octets () =
  assert (Net.ipv4_octets "192.168.0.1" = Some [192; 168; 0; 1]);
  assert (Net.ipv4_octets "256.0.0.1" = None);
  assert (Net.ipv4_octets "1.2.3" = None);
  assert (Net.ipv4_octets "1.2.3.4.5" = None);
  assert (Net.ipv4_octets "a.b.c.d" = None);
  assert (Net.ipv4_octets "0x10.0.0.1" = None);
  assert (Net.ipv4_octets "+1.2.3.4" = None);
  assert (Net.ipv4_octets " 1.2.3.4" = None);
  assert (Net.ipv4_octets "001.002.0003.4" = Some [1; 2; 3; 4])

let test_loopback_and_rfc1918 () =
  List.iter
    (fun address ->
      assert (Net.is_loopback_or_rfc1918 address);
      assert (Net.is_loopback_or_private address))
    ["::1"; "127.0.0.1"; "127.255.255.255"; "10.0.0.1"; "10.255.255.255";
     "172.16.0.1"; "172.31.255.255"; "192.168.1.1"];
  List.iter
    (fun address ->
      assert (not (Net.is_loopback_or_rfc1918 address));
      assert (not (Net.is_loopback_or_private address)))
    ["::2"; "8.8.8.8"; "172.32.0.1"; "172.15.0.1"; "192.169.0.1"; "11.0.0.1";
     "not-an-ip"]

let test_public_ipv4 () =
  List.iter (fun address -> assert (Net.is_public_ipv4 address))
    ["8.8.8.8"; "93.184.216.34"; "172.32.0.1"; "100.128.0.1";
     "223.255.255.255"];
  List.iter
    (fun address -> assert (not (Net.is_public_ipv4 address)))
    ["0.1.2.3"; "10.0.0.1"; "127.0.0.1"; "169.254.1.1"; "192.168.0.1";
     "224.0.0.1"; "239.255.255.255"; "240.0.0.1"; "255.255.255.255";
     "100.64.0.1"; "100.127.255.255";
     "172.16.0.1"; "172.31.255.255"; "192.0.2.1"; "198.51.100.1";
     "203.0.113.1"; "192.0.0.1"; "192.31.196.1"; "192.52.193.1";
     "192.88.99.1"; "192.175.48.1"; "192.12.109.1"; "198.18.0.1";
     "198.19.255.255"; "::1"; "not-an-ip"]

let test_resolution_contracts () =
  (match Net.resolve_ipv4_addresses ~kind:"test" "::1" with
   | Error error -> assert (error = "test host did not resolve to an IPv4 address")
   | Ok _ -> failwith "IPv6-only host produced an IPv4 result");
  (match Net.resolve_addresses ~kind:"test" "::1" with
   | Ok addresses -> assert (List.mem "::1" addresses)
   | Error error -> failwith error);
  (match Net.resolve_ipv4_addresses ~kind:"test" "127.0.0.1" with
   | Ok addresses -> assert (List.mem "127.0.0.1" addresses)
   | Error error -> failwith error)

let () =
  test_ipv4_octets ();
  test_loopback_and_rfc1918 ();
  test_public_ipv4 ();
  test_resolution_contracts ();
  print_endline "test_net: ok"
