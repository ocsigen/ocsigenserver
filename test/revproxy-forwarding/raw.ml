(* An upstream server for the tests of the reverse proxy and of the HTTP
   client, on the port given as argument, that answers with raw responses,
   which Ocsigen Server would not send, then closes the connection. It serves
   one connection at a time. For /endless, it sends a body that does not end,
   until the connection is closed from the other side, and then says so on its
   standard output. For /reset, it resets the connection, as a server that
   crashes. For /silent, it does not answer, and says on its standard output
   when the connection is closed from the other side. For /stalled, it reads
   nothing after the head of the request, until the next connection: it then
   reads the rest, and says on its standard output when the connection is
   closed from the other side. For /upload, it reads the body of the request,
   and answers with its length. For /interim, it reads the body of the
   request, and sends interim responses (1xx) before the final one, whose
   body gives the Expect header of the request. *)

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
  ; "/malformed", "not an HTTP status line\r\n\r\n"
  ]

(* The headers of the request, with lowercase names. *)
let rec read_headers ic =
  match String.trim (input_line ic) with
  | "" -> []
  | line -> (
    match String.index_opt line ':' with
    | Some i ->
        ( String.lowercase_ascii (String.sub line 0 i)
        , String.trim (String.sub line (i + 1) (String.length line - i - 1))
        )
        :: read_headers ic
    | None -> read_headers ic
  )

(* [read_body ic headers] reads the body of the request, of the length that
   [headers] give, and is its length. *)
let read_body ic headers =
  let length =
    Option.fold ~none:0 ~some:int_of_string
      (List.assoc_opt "content-length" headers)
  in
  ignore (really_input_string ic length);
  length

let upload ic oc headers =
  let body = Printf.sprintf "received %d bytes\n" (read_body ic headers) in
  Printf.fprintf oc
    "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: %d\r\n\r\n%s"
    (String.length body) body;
  close_out oc

let interim ic oc headers =
  ignore (read_body ic headers);
  let body =
    "expect: "
    ^ Option.value ~default:"-" (List.assoc_opt "expect" headers)
    ^ "\n"
  in
  Printf.fprintf oc
    "HTTP/1.1 100 Continue\r\n\
     \r\n\
     HTTP/1.1 103 Early Hints\r\n\
     Link: </style.css>; rel=preload\r\n\
     \r\n\
     HTTP/1.1 200 OK\r\n\
     Connection: close\r\n\
     Content-Length: %d\r\n\
     \r\n\
     %s"
    (String.length body) body;
  close_out oc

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
  ( try
      while true do
        ignore (input_char ic)
      done
    with End_of_file | Sys_error _ -> ()
  );
  print_endline "/silent: connection closed";
  close_in_noerr ic

(* The connections of /stalled, not read since the head of the request. *)
let stalled = ref []

let drain fd =
  let buffer = Bytes.create 65536 in
  let rec read () = if Unix.read fd buffer 0 65536 > 0 then read () in
  ( try read ()
    with Unix.Unix_error (error, _, _) ->
      print_endline ("/stalled: " ^ Unix.error_message error)
  );
  print_endline "/stalled: connection closed";
  Unix.close fd

let answer fd =
  let ic = Unix.in_channel_of_descr fd and oc = Unix.out_channel_of_descr fd in
  let path =
    match String.split_on_char ' ' (input_line ic) with
    | _ :: path :: _ -> path
    | _ -> ""
  in
  let headers = read_headers ic in
  match path with
  | "/endless" -> endless oc
  | "/silent" -> silent ic
  | "/upload" -> upload ic oc headers
  | "/stalled" -> stalled := fd :: !stalled
  | "/interim" -> interim ic oc headers
  | "/reset" ->
      Unix.setsockopt_optint fd Unix.SO_LINGER (Some 0);
      Unix.close fd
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
    List.iter drain !stalled;
    stalled := [];
    try answer fd with End_of_file | Sys_error _ -> Unix.close fd
  done
