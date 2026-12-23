open Lwt.Infix

let section = Logs.Src.create "ocsigen:cohttp"

module Http_server = Httpd_lwt_ssl

exception Ocsigen_http_error of Ocsigen_cookie_map.t * Cohttp.Code.status

exception
  Ext_http_error of Cohttp.Code.status * string option * Cohttp.Header.t option

(** print_request Print request for debug
    @param out_ch output for debug
    @param request Cohttp request *)

let _print_request fmt request =
  Format.fprintf fmt "%s [%s/%s]:\n"
    (Uri.to_string (Cohttp.Request.uri request))
    Cohttp.(Code.string_of_version (Request.version request))
    Cohttp.(Code.string_of_method (Request.meth request));
  Cohttp.Header.iter
    (fun key value -> Format.fprintf fmt "\t%s = %s\n" key value)
    (Cohttp.Request.headers request)

exception Ocsigen_is_dir of (Request.t -> Uri.t)

(* A CR or LF in the value of a header would end it, and text injected by a
   client in a value could add other headers (response splitting). A [;] in a
   cookie would add attributes to it. The response is checked before it is sent,
   and replaced by an error if something cannot be written. *)
module Field_check = struct
  let is_tchar = Ocsigen_http.Http1.is_tchar
  let is_field_value_char = Ocsigen_http.Http1.is_field_value_char

  (* Cookie names are not always tokens: those of Eliom contain the path of
     the site, with "/" and possibly spaces. *)
  let is_cookie_name_char = function
    | ';' | '=' -> false
    | c -> is_field_value_char c

  let is_cookie_value_char c = c <> ';' && is_field_value_char c

  let header_error headers =
    Cohttp.Header.to_list headers
    |> List.find_map (fun (name, value) ->
        if name = "" || not (String.for_all is_tchar name)
        then Some (Printf.sprintf "the header name %S is not a token" name)
        else if not (String.for_all is_field_value_char value)
        then Some ("the value of header " ^ name ^ " has a forbidden character")
        else None
    )

  let cookie_error cookies =
    Ocsigen_cookie_map.Map_path.to_seq cookies
    |> Seq.find_map (fun (_, cookies) ->
        Ocsigen_cookie_map.Map_inner.to_seq cookies
        |> Seq.find_map (fun (name, cookie) ->
            if name = ""
            then Some "a cookie has an empty name"
            else if not (String.for_all is_cookie_name_char name)
            then
              Some
                (Printf.sprintf "the cookie name %S has a forbidden character"
                   name
                )
            else
              match cookie with
              | Ocsigen_cookie_map.OSet (_, value, _)
                when not (String.for_all is_cookie_value_char value) ->
                  Some
                    ("the value of cookie " ^ name
                   ^ " has a forbidden character"
                    )
              | Ocsigen_cookie_map.OSet _ | Ocsigen_cookie_map.OUnset -> None
        )
    )

  (* [response_error response] describes the first header or cookie of
     [response] that cannot be sent, without its value, which may be
     private. *)
  let response_error response =
    match
      header_error (Cohttp.Response.headers (Response.response response))
    with
    | Some _ as e -> e
    | None -> cookie_error (Response.cookies response)
end

(* Access log in the Apache/nginx Combined Log Format:
   %h %l %u %t "%r" %>s %b "%{Referer}i" "%{User-agent}i"
   https://httpd.apache.org/docs/current/logs.html#combined *)
module Access_log = struct
  (* Offset of local time from UTC, in minutes, robust across day boundaries. *)
  let timezone_offset t =
    let l = Ocsigen_base.Lib.Date.localtime t
    and u = Ocsigen_base.Lib.Date.gmtime t in
    let day_diff =
      if l.Unix.tm_year <> u.Unix.tm_year
      then compare l.Unix.tm_year u.Unix.tm_year
      else compare l.Unix.tm_yday u.Unix.tm_yday
    in
    (((day_diff * 24) + l.Unix.tm_hour - u.Unix.tm_hour) * 60)
    + l.Unix.tm_min - u.Unix.tm_min

  let time t =
    let tm = Ocsigen_base.Lib.Date.localtime t in
    let off = timezone_offset t in
    let sign = if off < 0 then '-' else '+' in
    let off = abs off in
    Printf.sprintf "[%02d/%s/%04d:%02d:%02d:%02d %c%02d%02d]" tm.Unix.tm_mday
      (Ocsigen_base.Lib.Date.name_of_month tm.Unix.tm_mon)
      (1900 + tm.Unix.tm_year) tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec
      sign (off / 60) (off mod 60)

  (* Escape characters that would break the format or allow log injection in
     attacker-controlled fields (request line, Referer, User-Agent). *)
  let escape s =
    let buf = Buffer.create (String.length s) in
    String.iter
      (fun c ->
        match c with
        | '"' -> Buffer.add_string buf "\\\""
        | '\\' -> Buffer.add_string buf "\\\\"
        | '\n' -> Buffer.add_string buf "\\n"
        | '\r' -> Buffer.add_string buf "\\r"
        | '\t' -> Buffer.add_string buf "\\t"
        | c when Char.code c < 0x20 || Char.code c = 0x7f ->
            Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
        | c -> Buffer.add_char buf c
      )
      s;
    Buffer.contents buf

  (* [bytes] is the size of the body as it was sent, without the framing. *)
  let line ~bytes request response =
    let quoted s = "\"" ^ escape s ^ "\"" in
    let header name =
      match Request.header request name with
      | Some s -> quoted s
      | None -> "\"-\""
    in
    let user =
      match Request.remote_user request with
      | Some u when u <> "" -> escape u
      | _ -> "-"
    in
    let request_line =
      (* string_of_version already yields "HTTP/1.1". *)
      Printf.sprintf "%s %s %s"
        (Cohttp.Code.string_of_method (Request.meth request))
        (Uri.path_and_query (Request.uri request))
        (Cohttp.Code.string_of_version (Request.version request))
    in
    let status =
      (* Read from the Cohttp response: [Response.status] fails on a [`Code _]
         status, such as 421, which Cohttp has no constructor for. *)
      Cohttp.Code.code_of_status
        (Cohttp.Response.status (Response.response response))
    in
    Printf.sprintf "%s - %s %s %s %d %d %s %s"
      (Request.client_ip_to_string request)
      user
      (time (Request.timeofday request))
      (quoted request_line) status bytes
      (header Ocsigen_http.Header.Name.referer)
      (header Ocsigen_http.Header.Name.user_agent)
end

(* Whether a message of [version] with [headers] lets the connection be kept
   alive (RFC 9112, section 9.3). The Connection header is a list of
   case-insensitive options, such as "Keep-Alive" or "keep-alive, TE", which
   [Http.Request.is_keep_alive] takes as a request to close. *)
let allows_keep_alive version headers =
  let options = Ocsigen_http.Header.connection_options headers in
  (not (List.mem "close" options))
  &&
  match version with
  | `HTTP_1_1 -> true
  | `HTTP_1_0 | `Other _ -> List.mem "keep-alive" options

(* The client did not send the body of its request in time. *)
exception Body_timeout

(* The body of a request:
   - Reading more than <maxrequestbodysize> bytes fails with
     [Ocsigen_Request_too_long], which the server answers with 413. When the
     announced length is above the limit, the first read fails, before any of
     the body is read.
   - Reading fails with [Request.Truncated_body] if the client leaves before
     the end of the body, so that it is not handled as if it were complete. *)
let request_body cohttp_request (http_request : Http_server.request) =
  let too_long () = Lwt.fail Ocsigen_base.Lib.Ocsigen_Request_too_long in
  let exceeds n =
    match Config.get_maxrequestbodysize () with
    | Some limit -> Int64.compare n limit > 0
    | None -> false
  in
  let received = ref 0L in
  let check = function
    | Ok (Some chunk as c) ->
        received := Int64.add !received (Int64.of_int (String.length chunk));
        if exceeds !received then too_long () else Lwt.return c
    | Ok None -> Lwt.return_none
    | Error `Timeout -> Lwt.fail Body_timeout
    | Error (`Too_large _) -> too_long ()
    | Error (`Closed _) -> Lwt.fail Request.Truncated_body
  in
  if Http_server.Body.is_empty http_request.body
  then `Empty
  else
    match
      Http.Header.get_transfer_encoding (Http.Request.headers cohttp_request)
    with
    | Http.Transfer.Fixed length when exceeds length ->
        `Stream (Lwt_stream.from too_long)
    | Http.Transfer.Fixed _ | Http.Transfer.Chunked | Http.Transfer.Unknown ->
        `Stream
          (Lwt_stream.from (fun () ->
               Http_server.Body.next http_request.body >>= check
           )
          )

(* The response for an error [status]. Never leak the OCaml exception
   (constructor names, file paths, ...) to the client: the details stay in the
   logs. The client only gets the generic status reason phrase, or the explicit
   message [msg] an extension chose to expose through [Ext_http_error]. *)
let error_response ?headers ?msg (status : Cohttp.Code.status) =
  let status = (status :> Cohttp.Code.status_code) in
  let body =
    match msg with
    | Some msg -> msg
    | None -> Cohttp.Code.(reason_phrase_of_code (code_of_status status))
  in
  Response.respond_error ?headers ~status ~body ()

let cohttp_version = function
  | 1, 0 -> `HTTP_1_0
  | 1, 1 -> `HTTP_1_1
  | major, minor -> `Other (Printf.sprintf "HTTP/%d.%d" major minor)

(* The failure of the body of a response whose client has left. *)
exception Response_interrupted of exn

(* The errors of httpd: mostly the exceptions of the body of a response, raised
   while it is sent. The response is cut short. *)
let on_error _request exn _backtrace =
  match exn with
  | Response_interrupted exn ->
      Logs.debug ~src:section (fun fmt ->
          fmt "Response interrupted, its client having left: %s"
            (Printexc.to_string exn)
      )
  | Unix.Unix_error (error, "accept", _) ->
      Logs.err ~src:section (fun fmt ->
          fmt "Cannot accept a connection: %s" (Unix.error_message error)
      )
  | exn ->
      Logs.err ~src:section (fun fmt ->
          fmt "Unhandled exception: %s" (Printexc.to_string exn)
      )

(* Sends [response], in answer to [http_request]. Its body is written as httpd
   asks for it, or released if it is not sent. *)
let send
    (http_request : Http_server.request)
    request
    response
    ~client_left
    ~keep_alive_requested
    ~on_sent =
  let res, write_body =
    Response.to_wire ~meth:(Request.meth request)
      ~version:(Request.version request) response
  in
  let headers =
    let headers = Http.Response.headers res in
    match http_request.protocol with
    | `Http2 -> headers
    | `Http1 ->
        (* The connection is kept alive if both the request and the response
           allow it, and the response says whether it is. *)
        if
          keep_alive_requested
          && allows_keep_alive (Http.Response.version res) headers
        then Http.Header.add_unless_exists headers "connection" "keep-alive"
        else Http.Header.replace headers "connection" "close"
  in
  let body =
    match Response.Body.to_string_opt (Response.body response) with
    | Some text ->
        (* Much cheaper than a stream. *)
        Http_server.String text
    | None ->
        let started = ref false and cut = ref false in
        let release () =
          if not !started
          then
            Lwt.async (fun () -> Response.Body.release (Response.body response))
        in
        let length =
          match Response.Body.transfer_encoding (Response.body response) with
          | Cohttp.Transfer.Fixed length -> Some length
          | Cohttp.Transfer.Chunked | Cohttp.Transfer.Unknown -> None
        in
        Http_server.push_stream ?length ~release http_request (fun push ->
            started := true;
            Lwt.catch
              (fun () ->
                write_body (function
                  | "" -> Lwt.return_unit
                  | chunk -> (
                      push chunk >>= function
                      | Ok () -> Lwt.return_unit
                      | Error _ ->
                          cut := true;
                          Lwt.fail (Unix.Unix_error (Unix.EPIPE, "write", ""))
                    )
                )
              )
              (fun exn ->
                if !cut || client_left ()
                then Lwt.fail (Response_interrupted exn)
                else Lwt.reraise exn
              )
        )
  in
  Http_server.response ~on_sent
    ~headers:(Http.Header.to_list headers)
    (Http.Status.to_int (Http.Response.status res))
    body

let client_conn_of_peer = function
  | Some (Unix.ADDR_INET (ip, port)) -> `Inet (Ipaddr_unix.of_inet_addr ip, port)
  | Some (Unix.ADDR_UNIX path) -> `Unix path
  | None -> `Unknown

let handler ~ssl ~address ~port ~connector (http_request : Http_server.request)
    =
  (* Resolved once the client leaves, or resets the request over HTTP/2, and at
     the latest when the response is over: no callback stays on a promise of the
     connection, on which they would pile up. Lazy, since httpd reads ahead to
     see the client leave, which has a cost. *)
  let over, wake_over = Lwt.wait () in
  let finished () =
    if Lwt.is_sleeping over then Lwt.wakeup_later wake_over ()
  in
  let connection_closed =
    lazy
      (let _unwatch : unit -> unit =
         Http_server.watch_client http_request (fun _ -> finished ())
       in
       over
      )
  in
  let client_left () = not (Lwt.is_sleeping over) in
  let version = cohttp_version http_request.version
  and headers = Http.Header.of_list http_request.headers
  and meth =
    Cohttp.Code.method_of_string (Navette_kit.Method.to_string http_request.meth)
  and target = http_request.target in
  let cohttp_request = Http.Request.make ~meth ~version ~headers target in
  let keep_alive_requested = allows_keep_alive version headers in
  let filenames = ref [] in
  let handle_error exn =
    (* The client only gets a generic message (below), so the logs must say
       what went wrong: as an error when the server failed, as a warning when
       a file could not be read, and as information when the request was bad.
       The answers an extension chose on purpose stay at the debug level. *)
    let log level what =
      Logs.msg ~src:section level (fun fmt ->
          fmt
            ("%s while handling request." ^^ "@\n%s")
            what (Printexc.to_string exn)
      )
    in
    let headers, ret_code, explicit_msg, cookies =
      match exn with
      | Ocsigen_http_error (cookies, code) ->
          log Logs.Debug "Got exception";
          None, code, None, cookies
      | Unix.Unix_error (Unix.EACCES, _, _) ->
          log Logs.Warning "Permission denied";
          None, `Forbidden, None, Ocsigen_cookie_map.empty
      | Ext_http_error (code, msg, headers) ->
          log Logs.Debug "Got exception";
          headers, code, msg, Ocsigen_cookie_map.empty
      | Ocsigen_base.Lib.Ocsigen_Bad_Request ->
          log Logs.Info "Bad request";
          None, `Bad_request, None, Ocsigen_cookie_map.empty
      (* The body parsers of [Request.post_params] read it through an
         [Ocsigen_stream], which wraps its failures in [Interrupted]. *)
      | Request.Truncated_body
      | Ocsigen_base.Ocsigen_stream.Interrupted Request.Truncated_body ->
          Logs.info ~src:section (fun fmt ->
              fmt "The body of a request ended before its Content-Length"
          );
          None, `Bad_request, None, Ocsigen_cookie_map.empty
      | Ocsigen_base.Lib.Ocsigen_Request_too_long
      | Ocsigen_base.Ocsigen_stream.Interrupted
          Ocsigen_base.Lib.Ocsigen_Request_too_long ->
          Logs.info ~src:section (fun fmt ->
              fmt
                "Request body too large (see the <maxrequestbodysize> and \
                 <maxuploadfilesize> configuration options)"
          );
          None, `Request_entity_too_large, None, Ocsigen_cookie_map.empty
      | Ocsigen_base.Lib.Input_is_too_large ->
          Logs.warn ~src:section (fun fmt ->
              fmt
                "Request body too large to be decoded in memory (see the \
                 <maxrequestbodysizeinmemory> and <netbuffersize> \
                 configuration options)"
          );
          None, `Request_entity_too_large, None, Ocsigen_cookie_map.empty
      (* The body of the request did not arrive in time. httpd has ended the
         request, so nobody reads this answer, and has logged why. The access
         log records the request with this status all the same, as nginx and
         Apache do. *)
      | Body_timeout | Ocsigen_base.Ocsigen_stream.Interrupted Body_timeout ->
          log Logs.Debug "Got exception";
          None, `Request_timeout, None, Ocsigen_cookie_map.empty
      | _ ->
          log Logs.Error "Error";
          None, `Internal_server_error, None, Ocsigen_cookie_map.empty
    in
    Response.add_cookies
      (error_response ?headers ?msg:explicit_msg ret_code)
      cookies
  in
  (* TODO: equivalent of Ocsigen_range *)
  let request =
    Request.make ~address ~port ~ssl ~filenames
      ~client_conn:(client_conn_of_peer http_request.peer)
      ~body:(request_body cohttp_request http_request)
      ~connection_closed cohttp_request
  in
  let action =
    match meth with
    | `CONNECT ->
        (* The server is not a forward proxy. *)
        `Reject (`Not_implemented, "CONNECT is not supported")
    | _ when not (Ocsigen_http.Http1.valid_host headers) ->
        `Reject (`Bad_request, "invalid Host")
    | `OPTIONS when target = "*" -> `Server_options
    | _ -> `Serve
  in
  Lwt.finalize
    (fun () ->
      Lwt.catch
        (fun () ->
          match action with
          | `Serve -> connector request
          | `Server_options ->
              (* For the server as a whole (RFC 9110, section 9.3.7), a
                   fixed list: the methods of static files (GET and HEAD) and
                   of Eliom services (also POST, PUT and DELETE). The server
                   does not know which extensions serve which resources.
                   CONNECT is refused above. *)
              let headers =
                Cohttp.Header.init_with "allow"
                  "GET, HEAD, POST, PUT, DELETE, OPTIONS"
              in
              Lwt.return
                (Response.respond_string ~headers ~status:`OK ~body:"" ())
          | `Reject (status, reason) ->
              Logs.info ~src:section (fun fmt ->
                  fmt "Request from %s rejected: %s"
                    (Request.client_ip_to_string request)
                    reason
              );
              Lwt.return (error_response status)
        )
        (function
          | Ocsigen_is_dir fun_request ->
              let headers =
                fun_request request |> Uri.to_string
                |> Cohttp.Header.init_with "location"
              and status = `Moved_permanently in
              Lwt.return (Response.respond_string ~headers ~status ~body:"" ())
          | exn -> Lwt.return (handle_error exn)
          )
      >>= fun response ->
      ( match Field_check.response_error response with
        | None -> Lwt.return response
        | Some what ->
            Logs.err ~src:section (fun fmt ->
                fmt "Response replaced by a 500 error: %s" what
            );
            (* Its body, which will not be sent, may hold a file open. *)
            Response.Body.release (Response.body response) >|= fun () ->
            error_response `Internal_server_error
        )
      >>= fun response ->
      (* The access log has a line for each response, written once it is sent,
         or cut: its size is known then. *)
      let on_sent {Httpd.Server.bytes; _} =
        finished ();
        Messages.accesslog (Access_log.line ~bytes request response)
      in
      (* The connection is closed after a rejected request, which is safer. *)
      let keep_alive_requested =
        keep_alive_requested
        &&
        match action with
        | `Reject _ -> false
        | `Serve | `Server_options -> true
      in
      Lwt.return
        (send http_request request response ~client_left ~keep_alive_requested
           ~on_sent
        )
    )
    (fun () ->
      (* The uploaded files. This runs once the response is computed, before
          its body is written, and again once the body is decoded, for the
          files created in between if the application did not wait for them.
          The application may have moved them, to keep them. *)
      let remove_uploaded_files () =
        let files = !filenames in
        filenames := [];
        List.iter
          (fun a ->
            try Unix.unlink a with
            | Unix.Unix_error (Unix.ENOENT, _, _) -> ()
            | Unix.Unix_error _ as exn ->
                Logs.warn ~src:section (fun fmt ->
                    fmt
                      ("Error while removing file %s" ^^ "@\n%s")
                      a (Printexc.to_string exn)
                )
          )
          files
      in
      remove_uploaded_files ();
      Request.on_post_data_decoded request remove_uploaded_files;
      Lwt.return_unit
    )

let client_conn_to_string = function
  | `Inet (ip, _) -> Ipaddr.to_string ip
  | `Forwarded_for _ | `Unix _ | `Unknown -> "a local client"

(* What httpd refuses itself. A malformed request is logged as those that
   [handler] rejects. *)
let on_refused ~ssl ~address ~port peer refusal =
  let client_conn = client_conn_of_peer peer in
  let client = client_conn_to_string client_conn in
  match refusal with
  | Httpd.Server.Refused_connection reason ->
      Logs.info ~src:section (fun fmt ->
          fmt "Connection of %s refused: %s" client reason
      )
  | Httpd.Server.Slow_client {during; _} ->
      Logs.info ~src:section (fun fmt ->
          fmt "Giving up on %s, which was too slow %s" client
            ( match during with
            | `Handshake -> "during the TLS handshake"
            | `Headers -> "while sending the headers of a request"
            | `Body -> "while sending the body of a request"
            | `Response -> "while reading a response"
            )
      )
  | Httpd.Server.Refused_request {status; meth; target} ->
      let request =
        Request.make ~address ~port ~ssl ~filenames:(ref []) ~client_conn
          ~body:`Empty
          ~connection_closed:(lazy Lwt.return_unit)
          (Http.Request.make
             ~meth:
               (Cohttp.Code.method_of_string (Option.value ~default:"-" meth))
             (Option.value ~default:"" target)
          )
      in
      Logs.info ~src:section (fun fmt ->
          fmt "Request from %s rejected by httpd with %d" client status
      );
      Messages.accesslog
        (Access_log.line ~bytes:0 request
           (Response.make
              (Cohttp.Response.make
                 ~status:(Cohttp.Code.status_of_code status)
                 ()
              )
           )
        )

let shutdown timeout =
  let process =
    match timeout with Some f -> Lwt_unix.sleep f | None -> Lwt.return_unit
  in
  ignore (process >>= fun () -> exit 0 : unit Lwt.t)

(* The TLS context of a service. It requires TLS 1.2 at minimum (TLS 1.0 and
   1.1 are deprecated, RFC 8996) and lets the server choose the cipher. The
   <ciphers>, <dhfile> and <curve> entries of the <ssl> configuration are
   honoured. *)
let tls_context (crt, key, password) =
  (* A context for TLS 1.3 only, the protocols that accept all versions being
     deprecated, then opened to TLS 1.2. *)
  let ctx = Ssl.create_context Ssl.TLSv1_3 Ssl.Server_context in
  Ssl.set_min_protocol_version ctx Ssl.TLSv1_2;
  Ssl.honor_cipher_order ctx;
  ( match Config.get_ssl_info () with
  | None -> ()
  | Some {Config.ssl_ciphers; ssl_dhfile; ssl_curve; _} ->
      Option.iter (Ssl.set_cipher_list ctx) ssl_ciphers;
      Option.iter (Ssl.init_dh_from_file ctx) ssl_dhfile;
      Option.iter (Ssl.init_ec_from_named_curve ctx) ssl_curve
  );
  Option.iter (Ssl.set_password_callback ctx) password;
  Ssl.use_certificate ctx crt key;
  (* HTTP/2 if the client offers it. *)
  Ssl.set_context_alpn_select_callback ctx (fun offered ->
      List.find_opt
        (fun protocol -> List.mem protocol offered)
        ["h2"; "http/1.1"]
  );
  ctx

(* The number of listening sockets. *)
let services = ref 0

(* The connections of all the services, which <maxconnected> bounds together.
   Each listening socket may hold one more, accepted and waiting for its
   place. *)
let pool = lazy (Httpd.Server.Pool.create ~max_connections:1 ())

let get_number_of_connected () =
  if Lazy.is_val pool
  then Httpd.Server.Pool.connections (Lazy.force pool)
  else 0

let update_pool () =
  Httpd.Server.Pool.set_max_connections (Lazy.force pool)
    (max 1 (Config.get_max_number_of_connections () - !services))

let string_of_sockaddr = function
  | Unix.ADDR_UNIX path -> path
  | Unix.ADDR_INET (addr, port) ->
      let addr = Unix.string_of_inet_addr addr in
      if String.contains addr ':'
      then Printf.sprintf "[%s]:%d" addr port
      else Printf.sprintf "%s:%d" addr port

(* A socket listening on [sockaddr]. An IPv6 socket accepts IPv6 connections
   only, whatever the default of the system: [`All] listens on IPv4 with a
   socket of its own. *)
let listening_socket sockaddr =
  let domain = Unix.domain_of_sockaddr sockaddr in
  Lwt.wrap (fun () -> Lwt_unix.socket domain Unix.SOCK_STREAM 0) >>= fun fd ->
  Lwt.catch
    (fun () ->
      Lwt_unix.setsockopt fd Unix.SO_REUSEADDR true;
      if domain = Unix.PF_INET6 then Lwt_unix.setsockopt fd Unix.IPV6_ONLY true;
      Lwt.catch
        (fun () -> Lwt_unix.bind fd sockaddr)
        (function
          | Unix.Unix_error (error, "bind", _) ->
              (* With the address, which the error does not give. *)
              Lwt.fail
                (Unix.Unix_error (error, "bind", string_of_sockaddr sockaddr))
          | exn -> Lwt.reraise exn
          )
      >|= fun () ->
      Lwt_unix.listen fd 128;
      Lwt_unix.set_close_on_exec fd;
      fd
    )
    (fun exn -> Lwt_unix.close fd >>= fun () -> Lwt.reraise exn)

(* The locks on the files [path ^ ".lock"] that the server holds while it
   listens on the Unix-domain sockets [path]. A lock is released when the
   server stops, however it stops, so a server that gets it knows that no
   other one uses the socket. The files stay open for the life of the server:
   closing one releases its lock. *)
let socket_locks = ref []

(* [lock_socket path] takes the lock of the socket [path]: [`Locked] when the
   server holds it now, [`Held] when another server holds it or when this one
   already listens on [path], whatever its spelling (a lock is not exclusive
   within a process, so its file is compared), and [`Unavailable error] when
   it cannot be taken, for instance on NFS without a lock daemon, or with a
   lock file of another user. *)
let lock_socket path =
  match
    Unix.openfile (path ^ ".lock")
      [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_CLOEXEC]
      0o600
  with
  | exception Unix.Unix_error (error, _, _) -> `Unavailable error
  | fd -> (
      let {Unix.st_dev; st_ino; _} = Unix.fstat fd in
      if List.mem_assoc (st_dev, st_ino) !socket_locks
      then (Unix.close fd; `Held)
      else
        match Unix.lockf fd Unix.F_TLOCK 0 with
        | () ->
            socket_locks := ((st_dev, st_ino), fd) :: !socket_locks;
            `Locked
        | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) ->
            Unix.close fd; `Held
        | exception Unix.Unix_error (error, _, _) ->
            Unix.close fd; `Unavailable error
    )

(* Whether a program listens on the Unix-domain socket [path]. The connection
   does not block: a full queue of connections also means that a program
   listens, except on BSD and macOS, which refuse it. *)
let socket_listened path =
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  Unix.set_nonblock fd;
  match Unix.connect fd (Unix.ADDR_UNIX path) with
  | () | (exception Unix.Unix_error ((Unix.EAGAIN | Unix.EINPROGRESS), _, _)) ->
      true
  | exception Unix.Unix_error (Unix.ECONNREFUSED, _, _) -> false

(* Before listening on the Unix-domain socket [path]: the server fails at once
   if another server uses it, as its lock tells. If the server gets the lock,
   a socket of its user left at [path] by a server that could not remove it
   is removed, unless a program that takes no lock, such as an earlier
   version of the server, still listens on it. A socket of another user and a
   file that is not a socket are kept: binding then fails. Without a lock,
   nothing is removed. *)
let claim_unix_socket path =
  match lock_socket path with
  | `Held -> raise (Unix.Unix_error (Unix.EADDRINUSE, "lock", path))
  | `Unavailable error ->
      Logs.warn ~src:section (fun fmt ->
          fmt "Cannot lock %s.lock (%s): a socket left there is not removed"
            path (Unix.error_message error)
      )
  | `Locked -> (
    match Unix.lstat path with
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
    | {Unix.st_kind = Unix.S_SOCK; st_uid; _} when st_uid = Unix.geteuid () ->
        if socket_listened path
        then raise (Unix.Unix_error (Unix.EADDRINUSE, "connect", path));
        Logs.info ~src:section (fun fmt ->
            fmt "Removing the socket %s, which no server uses" path
        );
        Unix.unlink path
    | _ -> ()
  )

let listening_sockets address port =
  let inet addr = Unix.ADDR_INET (addr, port) in
  match address with
  | `Unix path ->
      Lwt.wrap (fun () -> claim_unix_socket path) >>= fun () ->
      listening_socket (Unix.ADDR_UNIX path) >|= fun fd -> [fd]
  | `IPv4 addr | `IPv6 addr -> listening_socket (inet addr) >|= fun fd -> [fd]
  | `All ->
      listening_socket (inet Unix.inet_addr_any) >>= fun ipv4 ->
      Lwt.catch
        (fun () ->
          listening_socket (inet Unix.inet6_addr_any) >|= fun ipv6 ->
          [ipv4; ipv6]
        )
        (function
          | Unix.Unix_error
              ( (Unix.EAFNOSUPPORT | Unix.EPROTONOSUPPORT | Unix.EADDRNOTAVAIL)
              , _
              , _
              ) ->
              Logs.info ~src:section (fun fmt ->
                  fmt
                    "No IPv6 on this system: listening on port %d in IPv4 only"
                    port
              );
              Lwt.return [ipv4]
          | exn -> Lwt_unix.close ipv4 >>= fun () -> Lwt.reraise exn
          )

let max_listening_sockets = function
  | `All -> 2
  | `IPv4 _ | `IPv6 _ | `Unix _ -> 1

type listening =
  { address : Config.socket_type
  ; port : int
  ; ssl : bool
  ; tls : Ssl.context option
  ; sockets : Lwt_unix.file_descr list
  }

let listen ?ssl ~address ~port () =
  (* The TLS context is made first: if it fails, no socket is left listening
     without being served. *)
  let tls =
    match address, ssl with
    | `Unix _, _ | _, None -> None
    | _, Some ssl -> Some (tls_context ssl)
  in
  listening_sockets address port >|= fun sockets ->
  services := !services + List.length sockets;
  update_pool ();
  {address; port; ssl = Option.is_some ssl; tls; sockets}

(* The settings of httpd, from the current configuration. *)
let httpd_config () =
  let timeout seconds =
    if seconds <= 0 then infinity else float_of_int seconds
  in
  let client_timeout = timeout (Config.get_client_timeout ()) in
  { Httpd.Server.default_config with
    header_timeout = client_timeout
  ; read_timeout = client_timeout
  ; write_timeout = client_timeout
  ; idle_timeout = timeout (Config.get_keepalive_timeout ())
  ; min_data_rate = max 0 (Config.get_min_data_rate ())
  ; (* Looking up a header takes a time proportional to their number. *)
    max_headers = 64 * 1024
  ; (* The memory that the unread bodies of a connection can take over HTTP/2:
       <maxconnected> is 10000 by default. *)
    stream_window = 256 * 1024
  ; connection_window = 1024 * 1024
  }

(* Called for each new connection, before its TLS handshake. *)
let on_connection peer =
  let client =
    match peer with
    | Some (Unix.ADDR_INET (ip, _)) -> Some (Ipaddr_unix.of_inet_addr ip)
    | Some (Unix.ADDR_UNIX _) | None -> None
  in
  let limit = Config.get_max_connections_per_address () in
  match client with
  | Some ip when not (Per_address.acquire ~limit ip) ->
      Logs.info ~src:section (fun fmt ->
          fmt
            "Refusing a connection from %s, which already has %d (see \
             <maxconnectionsperaddress>)"
            (Ipaddr.to_string ip) limit
      );
      Httpd.Server.Refuse
  | _ ->
      Httpd.Server.admit
        ~on_close:(fun () -> Option.iter Per_address.release client)
        ()

let serve {address; port; ssl; tls; sockets} ~connector =
  let rec server =
    lazy
      (Http_server.create ?context:tls ~config:(httpd_config ())
         ~pool:(Lazy.force pool) ~on_error
         ~on_refused:(on_refused ~ssl ~address ~port)
         ~on_connection:(fun peer ->
           (* The configuration may have been reloaded: this connection is the
              first to use the new settings. *)
           let server = Lazy.force server and config = httpd_config () in
           if Http_server.config server <> config
           then Http_server.set_config server config;
           on_connection peer
         )
         (handler ~ssl ~address ~port ~connector)
      )
  in
  Lwt.join (List.map (Http_server.listen (Lazy.force server)) sockets)

let service ?ssl ~address ~port ~connector () =
  listen ?ssl ~address ~port () >>= serve ~connector
