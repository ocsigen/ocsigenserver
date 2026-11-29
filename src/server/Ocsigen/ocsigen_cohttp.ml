open Lwt.Infix

let section = Logs.Src.create "ocsigen:cohttp"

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

let connections = Hashtbl.create 256

let get_number_of_connected, incr_connected, decr_connected =
  (* TODO: Use Atomic once the 4.12 dependency is acceptable. *)
  let connected = ref 0 in
  (fun () -> !connected), (fun () -> incr connected), fun () -> decr connected

exception Ocsigen_is_dir of (Request.t -> Uri.t)

(* cohttp writes the headers as they are: a CR or LF in a value ends the
   header, and text injected by a client in a value could add other headers
   (response splitting). A [;] in a cookie would add attributes to it. The
   response is checked before it is sent, and replaced by an error if
   something cannot be written. *)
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

  let line request response =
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
    (* The response size is carried by the body transfer encoding, not a
       header: known for fixed-length bodies (e.g. static files), "-" when
       streamed with an unknown length, and 0 when no body is sent (HEAD). *)
    let bytes =
      if not (Response.sends_body ~meth:(Request.meth request) response)
      then "0"
      else
        match Response.Body.transfer_encoding (Response.body response) with
        | Cohttp.Transfer.Fixed n -> Int64.to_string n
        | Cohttp.Transfer.Chunked | Cohttp.Transfer.Unknown -> "-"
    in
    Printf.sprintf "%s - %s %s %s %d %s %s %s"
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

(* [body], checked against the length announced by [request] and against
   <maxrequestbodysize>:
   - Reading more than <maxrequestbodysize> bytes fails with
     [Ocsigen_Request_too_long], which the server answers with 413. When the
     announced length is above the limit, the first read fails, before any of
     the body is read. cohttp still reads and discards the rest of the body
     before the response is sent.
   - Reading fails with [Request.Truncated_body] if the body ends before the
     announced length. cohttp takes the end of the connection in the middle of
     a body of known length for the end of the body, so that a client that
     leaves in the middle of an upload would have it handled as if it were
     complete. A chunked body cannot be checked from here.
   - Reading also fails with [Request.Truncated_body], chunked or not, if the
     client resets the connection, or breaks its TLS session, before the end
     of the body: that is not an error of the server. *)
let checked_body request body =
  let length =
    match Http.Header.get_transfer_encoding (Http.Request.headers request) with
    | Http.Transfer.Fixed length -> Some length
    | Http.Transfer.Chunked | Http.Transfer.Unknown -> None
  and limit = Config.get_maxrequestbodysize () in
  match body, length, limit with
  | `Stream _, Some length, Some limit when Int64.compare length limit > 0 ->
      `Stream
        (Lwt_stream.from (fun () ->
             Lwt.fail Ocsigen_base.Lib.Ocsigen_Request_too_long
         )
        )
  | `Stream chunks, _, _ ->
      let received = ref 0L and cut = ref false in
      (* The client reset the connection, or broke its TLS session: the body
         ends there, also for the later reads. *)
      let truncated exn =
        Logs.debug ~src:section (fun fmt ->
            fmt "Reading a request body failed: %s" (Printexc.to_string exn)
        );
        cut := true;
        Lwt.fail Request.Truncated_body
      in
      (* cohttp wraps the errors of the socket ([Unix_error]) in an exception
         of its own, which [IO.catch] returns. Those caused by the client end
         the body; the others now go through as the bare [Unix_error], without
         cohttp's wrapper. The errors of TLS come as [Ssl.Read_error]. The
         connection guard fails its reads with [Timed_out], which goes
         through. A connection whose retransmissions or keep-alive probes time
         out fails with [ETIMEDOUT], or on Linux with [EHOSTUNREACH] or
         [ENETUNREACH]. *)
      let next_chunk () =
        if !cut
        then Lwt.fail Request.Truncated_body
        else
          Lwt.try_bind
            (fun () ->
              Cohttp_lwt_unix.Private.IO.catch (fun () -> Lwt_stream.get chunks)
            )
            (function
              | Ok chunk -> Lwt.return chunk
              | Error
                  ( Unix.Unix_error
                      ( ( Unix.ECONNRESET | Unix.ECONNABORTED | Unix.ETIMEDOUT
                        | Unix.EHOSTUNREACH | Unix.ENETUNREACH )
                      , _
                      , _
                      ) as exn
                  ) ->
                  truncated exn
              | Error exn -> Lwt.fail exn
              )
            (function
              | Ssl.Read_error _ as exn -> truncated exn
              | exn -> Lwt.reraise exn
              )
      in
      `Stream
        (Lwt_stream.from (fun () ->
             next_chunk () >>= function
             | Some chunk as c -> (
                 received :=
                   Int64.add !received (Int64.of_int (String.length chunk));
                 match limit with
                 | Some limit when Int64.compare !received limit > 0 ->
                     Lwt.fail Ocsigen_base.Lib.Ocsigen_Request_too_long
                 | Some _ | None -> Lwt.return c
               )
             | None -> (
               match length with
               | Some length when Int64.compare !received length < 0 ->
                   Lwt.fail Request.Truncated_body
               | Some _ | None -> Lwt.return_none
             )
         )
        )
  | body, _, _ -> body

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

let handler
    ~ssl ~address ~port ~connector ~guard (flow, conn) cohttp_request body =
  (* cohttp calls this once the headers of [cohttp_request] have arrived. *)
  Connection_guard.set_phase guard Connection_guard.Request;
  let keep_alive_requested =
    allows_keep_alive
      (Http.Request.version cohttp_request)
      (Http.Request.headers cohttp_request)
  in
  let filenames = ref [] in
  let edn = Conduit_lwt_unix.endp_of_flow flow in
  let client_conn =
    match edn with
    | `TCP (ip, port) | `TLS (_, `TCP (ip, port)) -> `Inet (ip, port)
    | `Unix_domain_socket path | `TLS (_, `Unix_domain_socket path) ->
        `Unix path
    | _ -> `Unknown
  in
  let connection_closed =
    try fst (Hashtbl.find connections conn)
    with Not_found ->
      let ((connection_closed, _) as p) = Lwt.wait () in
      Hashtbl.add connections conn p;
      incr_connected ();
      connection_closed
  in
  let handle_error exn =
    (* The client only gets a generic message (below), so the logs must say
       what went wrong: as an error when the server failed, as a warning when
       a file could not be read, and as information when the request was bad.
       The answers an extension chose on purpose stay at the debug level. *)
    (* The body parsers of [Request.post_params] and [Request.files] read the
       body through an [Ocsigen_stream], which wraps the failures of its reads
       in [Interrupted]: they are handled, and logged, as if the body had been
       read directly. *)
    let cause =
      match exn with
      | Ocsigen_base.Ocsigen_stream.Interrupted cause -> cause
      | exn -> exn
    in
    let log level what =
      Logs.msg ~src:section level (fun fmt ->
          fmt
            ("%s while handling request." ^^ "@\n%s")
            what (Printexc.to_string cause)
      )
    in
    let headers, ret_code, explicit_msg, cookies =
      match cause with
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
      | Request.Truncated_body ->
          Logs.info ~src:section (fun fmt ->
              fmt
                "The client closed or reset the connection before the end of \
                 the body of its request"
          );
          None, `Bad_request, None, Ocsigen_cookie_map.empty
      | Ocsigen_base.Lib.Ocsigen_Request_too_long ->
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
      (* The body of the request did not arrive in time. The socket is shut
         down before this is sent (see [Connection_guard]), and the closing is
         logged then. The access log records the request with this status all
         the same, as nginx and Apache do. *)
      | Connection_guard.Timed_out ->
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
  let meth =
    Ocsigen_http.Http1.request_method (Cohttp.Request.meth cohttp_request)
  in
  let cohttp_request =
    match meth with
    | Some meth -> {cohttp_request with Http.Request.meth}
    | None -> cohttp_request
  in
  (* TODO: equivalent of Ocsigen_range *)
  let request =
    Request.make ~address ~port ~ssl ~filenames ~client_conn
      ~body:(checked_body cohttp_request body)
      ~connection_closed cohttp_request
  in
  let version = Cohttp.Request.version cohttp_request
  and headers = Cohttp.Request.headers cohttp_request in
  let action =
    let target = Cohttp.Request.resource cohttp_request in
    match meth with
    | None -> `Reject (`Bad_request, "invalid method")
    | Some _ when not (Ocsigen_http.Http1.valid_field_values headers) ->
        `Reject (`Bad_request, "control character in a header field value")
    | Some `CONNECT ->
        (* The server is not a forward proxy. *)
        `Reject (`Not_implemented, "CONNECT is not supported")
    | Some meth -> (
      (* The asterisk-form target is for OPTIONS only, about the whole server
         (RFC 9112, section 3.2.4). *)
      match
        Ocsigen_http.Http1.check_host version headers ~target, meth, target
      with
      | Error reason, _, _ -> `Reject (`Bad_request, reason)
      | Ok (), `OPTIONS, "*" -> `Server_options
      | Ok (), _, "*" ->
          `Reject (`Bad_request, "asterisk-form target without OPTIONS")
      | Ok (), _, _ -> `Serve
    )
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
      (* cohttp drops the response without calling its writer if it fails to
         read the rest of the body of the request (a client too slow, or that
         leaves) or to write the headers; an exception raised below drops it
         too. Its body is then released once the connection is closed. On a
         connection kept alive, [Lwt.choose] detaches the callback from
         [connection_closed] once the writer starts, so that callbacks do not
         pile up there, one for each request. *)
      let writing, start_writing = Lwt.wait () in
      Lwt.on_success
        (Lwt.choose [writing; connection_closed])
        (fun () ->
          if Lwt.is_sleeping writing
          then
            Lwt.async (fun () -> Response.Body.release (Response.body response))
        );
      Messages.accesslog (Access_log.line request response);
      let res, write_body =
        Response.to_response_expert ~meth:(Request.meth request) ~version
          response
      in
      (* As cohttp does for the responses it writes itself, which expert
          responses are not: the connection is kept alive if both the request
          and the response allow it, and the response says whether it is.
          Once the response is written, the connection waits for the next
          request, or is closed. It is closed after a rejected request too,
          which is safer. *)
      let keep_alive =
        keep_alive_requested
        && ( match action with
          | `Reject _ -> false
          | `Serve | `Server_options -> true
          )
        && allows_keep_alive
             (Http.Response.version res)
             (Http.Response.headers res)
      in
      let res =
        let headers = Http.Response.headers res in
        { res with
          Http.Response.headers =
            ( if keep_alive
              then
                Http.Header.add_unless_exists headers "connection" "keep-alive"
              else Http.Header.replace headers "connection" "close"
            )
        }
      in
      Lwt.return
        ( res
        , fun ic oc ->
            Lwt.wakeup start_writing ();
            write_body ic oc >>= fun () ->
            if keep_alive
            then (
              Connection_guard.set_phase guard Connection_guard.Idle;
              Lwt.return_unit
            )
            else (
              Connection_guard.close guard;
              (* cohttp would read the next request, which may already be in
                  its buffer, out of reach of the guard: no request is served
                  after this one (RFC 9112, section 9.6). [Timed_out] ends the
                  connection quietly (see [serve_guarded]). *)
              Lwt.fail Connection_guard.Timed_out
            )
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

let conn_closed (_flow, conn) =
  try
    Lwt.wakeup (snd (Hashtbl.find connections conn)) ();
    Hashtbl.remove connections conn;
    decr_connected ()
  with Not_found -> ()

let stop, stop_wakener = Lwt.wait ()

let shutdown timeout =
  let process =
    match timeout with
    | Some f -> fun () -> Lwt_unix.sleep f
    | None -> fun () -> Lwt.return ()
  in
  ignore (Lwt.pick [process (); stop] >>= fun () -> exit 0 : unit Lwt.t)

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
  ctx

(* The socket of a connection, and the address of its client, for the
   transports a service listens on. *)
let socket_of_flow = function
  | Conduit_lwt_unix.TCP {Conduit_lwt_unix.fd; ip; _} -> Some (fd, Some ip)
  | Conduit_lwt_unix.Domain_socket {Conduit_lwt_unix.fd; _} -> Some (fd, None)
  | Conduit_lwt_unix.Tunnel _ | Conduit_lwt_unix.Vchan _ -> None

let limits () =
  { Connection_guard.timeout = max 0 (Config.get_client_timeout ())
  ; keepalive_timeout = max 0 (Config.get_keepalive_timeout ())
  ; min_rate = max 0 (Config.get_min_data_rate ())
  }

let client_to_string = function
  | Some ip -> Ipaddr.to_string ip
  | None -> "a local client"

(* A connection that exceeded its bounds is logged, and its socket shut down,
   so that its pending reads and writes fail at once, and so does anything the
   server would still try to send, such as a TLS close_notify. *)
let on_expiry ~fd ~client phase =
  Logs.info ~src:section (fun fmt ->
      fmt "Closing the connection of %s, which timed out %s"
        (client_to_string client)
        ( match phase with
        | Connection_guard.Handshake -> "during the TLS handshake"
        | Connection_guard.Headers -> "while sending the headers of a request"
        | Connection_guard.Idle | Connection_guard.Request ->
            "while sending a request or reading a response"
        | Connection_guard.Closing -> "while the connection was ending"
        )
  );
  try Lwt_unix.shutdown fd Unix.SHUTDOWN_ALL
  with Unix.Unix_error (Unix.ENOTCONN, _, _) -> ()

(* The TLS session of a connection, or [None] if the handshake failed, as it
   does for clients that are not speaking TLS, or did not complete in time. *)
let accept_tls ~guard ctx fd =
  Lwt.catch
    (fun () ->
      Connection_guard.run guard (fun () -> Lwt_ssl.ssl_accept fd ctx)
      >|= Option.some
    )
    (function
      | Connection_guard.Timed_out -> Lwt.return_none
      | (Ssl.Accept_error _ | Unix.Unix_error _) as exn ->
          Logs.info ~src:section (fun fmt ->
              fmt "TLS handshake failed: %s" (Printexc.to_string exn)
          );
          Lwt.return_none
      | exn -> Lwt.reraise exn
      )

(* Ends a connection: what remains of the response is sent, then [finish] is
   run, within the bounds of the closing phase. For TLS, [finish] sends a single
   close_notify alert: the close_notify of the client is not waited for (RFC
   8446, section 6.1), so that a client that never sends it cannot hold the
   connection. Nothing is sent on an expired connection, whose socket is shut
   down. The socket itself is closed by Conduit. *)
let end_connection ~guard oc ~finish =
  if Connection_guard.expired guard
  then Lwt.return_unit
  else (
    Connection_guard.set_phase guard Connection_guard.Closing;
    Lwt.catch
      (fun () -> Lwt_io.flush oc >>= fun () -> Connection_guard.run guard finish)
      (function
        | ( Connection_guard.Timed_out | Unix.Unix_error _ | Ssl.Write_error _
          | Ssl.Connection_error _ | Lwt_io.Channel_closed _ ) as exn ->
            Logs.debug ~src:section (fun fmt ->
                fmt "Could not end a connection: %s" (Printexc.to_string exn)
            );
            Lwt.return_unit
        | exn -> Lwt.reraise exn
        )
  )

(* Serves a connection whose bytes move through [read] and [write], plain or
   through TLS, each of them watched by [guard]. *)
let serve_guarded ~serve ~guard flow ~read ~write ~finish =
  let ic =
    Lwt_io.make ~mode:Lwt_io.input ~close:Lwt.return
      (Connection_guard.read guard read)
  and oc =
    Lwt_io.make ~mode:Lwt_io.output ~close:Lwt.return
      (Connection_guard.write guard write)
  in
  Lwt.finalize
    (fun () ->
      Lwt.catch
        (fun () -> serve ~guard flow ic oc)
        (function
          (* The expiry has been logged; or the connection was idle, and its
              closing is not worth a log. *)
          | Connection_guard.Timed_out -> Lwt.return_unit
          (* A TLS client that went away without ending its session, as many
              do. Logged here, since the error message of OpenSSL is read when
              the exception is printed, and the end of the connection would
              replace it. *)
          | (Ssl.Read_error _ | Ssl.Write_error _) as exn ->
              Logs.info ~src:section (fun fmt ->
                  fmt "TLS connection error: %s" (Printexc.to_string exn)
              );
              Lwt.return_unit
          | exn -> Lwt.reraise exn
          )
    )
    (fun () -> end_connection ~guard oc ~finish)

(* What [Cohttp_lwt_unix.Server.create] does, with its handler not exported,
   for an exception that escapes the serving of a connection. *)
let log_connection_error = function
  | Unix.Unix_error (error, func, arg) ->
      Logs.warn ~src:section (fun fmt ->
          fmt "Client connection error %s: %s(%S)" (Unix.error_message error)
            func arg
      )
  | exn ->
      Logs.err ~src:section (fun fmt ->
          fmt "Unhandled exception: %s" (Printexc.to_string exn)
      )

(* The number of listening sockets. Conduit stops accepting connections once
   their number, plus one for each socket waiting to accept one, exceeds
   <maxconnected>. *)
let services = ref 0

let string_of_sockaddr = function
  | Unix.ADDR_UNIX path -> path
  | Unix.ADDR_INET (addr, port) ->
      let addr = Unix.string_of_inet_addr addr in
      if String.contains addr ':'
      then Printf.sprintf "[%s]:%d" addr port
      else Printf.sprintf "%s:%d" addr port

(* A socket listening on [sockaddr], as Conduit makes them, except that an
   IPv6 socket accepts IPv6 connections only, whatever the default of the
   system: [`All] listens on IPv4 with a socket of its own. *)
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
  ; ctx : Conduit_lwt_unix.ctx
  ; sockets : Lwt_unix.file_descr list
  }

let listen ?ssl ~address ~port () =
  (* TLS is handled here rather than by Conduit, so that the handshake and the
     closing of a session are in the hands of the server. Its context is made
     first: if it fails, no socket is left listening without being served. *)
  let tls =
    match address, ssl with
    | `Unix _, _ | _, None -> None
    | _, Some ssl -> Some (tls_context ssl)
  in
  Conduit_lwt_unix.init () >>= fun ctx ->
  listening_sockets address port >|= fun sockets ->
  services := !services + List.length sockets;
  Connection_guard.set_capacity
    (Config.get_max_number_of_connections () - !services + 1);
  Connection_guard.start ();
  {address; port; ssl = Option.is_some ssl; tls; ctx; sockets}

let serve {address; port; ssl; tls; ctx; sockets} ~connector =
  (* We catch the INET_ADDR of the server *)
  let callback = handler ~ssl ~address ~port ~connector in
  let serve ~guard flow ic oc =
    let spec =
      Cohttp_lwt_unix.Server.make_expert ~conn_closed
        ~callback:(callback ~guard) ()
    in
    Cohttp_lwt_unix.Server.callback spec flow
      (Cohttp_lwt_unix.Private.Input_channel.create ic)
      oc
  in
  let serve_socket ~guard flow fd =
    match tls with
    | None ->
        serve_guarded ~serve ~guard flow ~read:(Lwt_bytes.read fd)
          ~write:(Lwt_bytes.write fd) ~finish:Lwt.return
    | Some tls -> (
        accept_tls ~guard tls fd >>= function
        | None -> Lwt.return_unit
        | Some sock ->
            Connection_guard.set_phase guard Connection_guard.Headers;
            serve_guarded ~serve ~guard flow ~read:(Lwt_ssl.read_bytes sock)
              ~write:(Lwt_ssl.write_bytes sock) ~finish:(fun () ->
                Lwt_ssl.close_notify sock >|= fun (_ : bool) -> ()
            )
      )
  in
  (* Serve each connection here rather than through
     [Cohttp_lwt_unix.Server.create], which does nothing more, so that its
     reads and writes can be watched. The channels made by Conduit are not
     used; Conduit closes the socket once the connection ends. *)
  let on_connection flow _ic _oc =
    match socket_of_flow flow with
    | None ->
        Logs.err ~src:section (fun fmt -> fmt "Unsupported kind of connection");
        Lwt.return_unit
    | Some (fd, client) ->
        let limit = Config.get_max_connections_per_address () in
        if
          not
            (Option.fold ~none:true
               ~some:(Connection_guard.Per_address.acquire ~limit)
               client
            )
        then (
          Logs.info ~src:section (fun fmt ->
              fmt
                "Refusing a connection from %s, which already has %d (see \
                 <maxconnectionsperaddress>)"
                (client_to_string client) limit
          );
          Lwt.return_unit
        )
        else
          (* The address is released whatever happens from now on, even
             if watching the connection fails. *)
          Lwt.finalize
            (fun () ->
              let guard =
                Connection_guard.create (limits ())
                  ( match tls with
                  | Some _ -> Connection_guard.Handshake
                  | None -> Connection_guard.Headers
                  )
                  ~on_expiry:(on_expiry ~fd ~client)
              in
              Lwt.finalize
                (fun () -> serve_socket ~guard flow fd)
                (fun () ->
                  Connection_guard.release guard;
                  Lwt.return_unit
                )
            )
            (fun () ->
              Option.iter Connection_guard.Per_address.release client;
              Lwt.return_unit
            )
  in
  (* Conduit serves a listening socket the same way whatever its domain: it
     tells a Unix-domain client by its address. *)
  Lwt.join
    (List.map
       (fun fd ->
         Conduit_lwt_unix.serve ~stop ~on_exn:log_connection_error ~ctx
           ~mode:(`TCP (`Socket fd))
           on_connection
       )
       sockets
    )
  >>= fun () -> Lwt.return (Lwt.wakeup stop_wakener ())

let service ?ssl ~address ~port ~connector () =
  listen ?ssl ~address ~port () >>= serve ~connector
