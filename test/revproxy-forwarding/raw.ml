(* An upstream server for the reverse proxy tests, on the port given as
   argument, that answers
   with raw responses, which Ocsigen Server would not send, then closes the
   connection. It serves one connection at a time. For /endless, it sends a
   body that does not end, until the connection is closed from the other side,
   and then says so on its standard output. For /silent, it does not answer,
   and says when the connection is closed. *)

let responses =
  [ ( "/http-1.0"
    , "HTTP/1.0 200 OK\r\n\
       Connection: close, X-Hop\r\n\
       X-Hop: 1\r\n\
       Keep-Alive: timeout=5\r\n\
       X-End: 1\r\n\
       \r\n\
       body ended by the connection\n" )
  ; ( "/length"
    , "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: 3\r\n\r\nok\n" )
  ]

let rec skip_headers ic =
  match input_line ic with "" | "\r" -> () | _ -> skip_headers ic

let endless oc =
  output_string oc
    "HTTP/1.1 200 OK\r\n\
     Connection: close\r\n\
     Content-Length: 1000000000000\r\n\
     \r\n";
  let chunk = String.make 65536 'a' in
  ( try
      while true do
        output_string oc chunk; flush oc
      done
    with Sys_error _ -> print_endline "/endless: connection closed"
  );
  close_out_noerr oc

let silent ic =
  print_endline "/silent: request received";
  ( try ignore (input_char ic : char)
    with End_of_file | Sys_error _ ->
      print_endline "/silent: connection closed"
  );
  close_in_noerr ic

let answer fd =
  let ic = Unix.in_channel_of_descr fd and oc = Unix.out_channel_of_descr fd in
  let path =
    match String.split_on_char ' ' (input_line ic) with
    | _ :: path :: _ -> path
    | _ -> ""
  in
  skip_headers ic;
  match path with
  | "/endless" -> endless oc
  | "/silent" -> silent ic
  | _ ->
      output_string oc
        (Option.value ~default:"HTTP/1.0 404 Not Found\r\n\r\n"
           (List.assoc_opt path responses)
        );
      close_out oc

let () =
  let port =
    match Sys.argv with
    | [|_; port|] -> int_of_string port
    | _ -> failwith "usage: raw.exe PORT"
  in
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let socket = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt socket Unix.SO_REUSEADDR true;
  Unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen socket 16;
  while true do
    let fd, _ = Unix.accept socket in
    try answer fd with End_of_file | Sys_error _ -> Unix.close fd
  done
