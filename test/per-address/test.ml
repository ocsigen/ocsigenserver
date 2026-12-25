(* Unit tests of [Ocsigen.Per_address]. *)

module P = Ocsigen.Per_address

let () =
  let ip = Ipaddr.of_string_exn in
  let acquire s =
    Printf.printf "acquire %s: %b\n" s (P.acquire ~limit:2 (ip s))
  in
  acquire "192.0.2.1";
  acquire "192.0.2.1";
  acquire "192.0.2.1";
  acquire "192.0.2.2";
  P.release (ip "192.0.2.1");
  acquire "192.0.2.1";
  acquire "::ffff:192.0.2.2";
  acquire "::ffff:192.0.2.2";
  acquire "2001:db8:1:2::1";
  acquire "2001:db8:1:2:ffff::7";
  acquire "2001:db8:1:2:abcd::1";
  acquire "2001:db8:1:3::1";
  Printf.printf "count 2001:db8:1:2::42: %d\n" (P.count (ip "2001:db8:1:2::42"));
  List.iter
    (fun s -> P.release (ip s))
    ["192.0.2.1"; "192.0.2.1"; "192.0.2.2"; "192.0.2.2"];
  Printf.printf "count 192.0.2.1 after its releases: %d\n"
    (P.count (ip "192.0.2.1"));
  Printf.printf "no limit: %b\n"
    (List.for_all
       (fun _ -> P.acquire ~limit:0 (ip "198.51.100.1"))
       (List.init 1000 Fun.id)
    )
