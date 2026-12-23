(* Tests of Ocsigen_http.Http1. *)

let show_host host =
  Printf.printf "%S: %b\n" host
    (Ocsigen_http.Http1.valid_host (Http.Header.of_list ["Host", host]))

let () =
  print_endline "== valid_host";
  Printf.printf "(no field): %b\n"
    (Ocsigen_http.Http1.valid_host (Http.Header.init ()));
  List.iter show_host
    [ ""
    ; "example.org"
    ; "example.org:8080"
    ; "example.org:"
    ; "192.0.2.1:80"
    ; "[2001:db8::1]:80"
    ; "my_host-1.example.org"
    ];
  print_endline "-- invalid values";
  List.iter show_host
    [ "ex%41mple.org"
    ; "admin.test%0Aevil"
    ; "[fe80::1%25eth0]"
    ; "user@example.org"
    ; "example.org/x"
    ; "evil,x.admin.test"
    ; "b\xc3\xbccher.example"
    ; "a b"
    ];
  List.iter
    (fun c -> show_host (Printf.sprintf "a%cb" c))
    ['~'; '!'; '$'; '&'; '\''; '('; ')'; '*'; '+'; ';'; '=']
