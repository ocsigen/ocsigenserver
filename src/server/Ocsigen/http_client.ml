open Lwt.Infix
module Net = Cohttp_lwt_unix.Net
module Request = Cohttp_lwt_unix.Request
module Response = Cohttp_lwt_unix.Response

let section = Logs.Src.create "ocsigen:http-client"

(* [server uri] is [uri] without its path and query, which may carry data that
   do not belong in the logs. *)
let server uri =
  Uri.to_string
    (Uri.make ?scheme:(Uri.scheme uri) ?host:(Uri.host uri) ?port:(Uri.port uri)
       ()
    )

(* [send oc ~headers ~body ~absolute_form meth uri] writes the request on [oc].
   As in cohttp, its body is framed according to [headers], or else to [body]:
   chunked for a stream. *)
let send oc ~headers ~body ~absolute_form meth uri =
  let encoding =
    match Cohttp.Header.get_transfer_encoding headers with
    | Cohttp.Transfer.Unknown -> Cohttp_lwt.Body.transfer_encoding body
    | encoding -> encoding
  in
  Request.write ~flush:false
    (fun writer -> Cohttp_lwt.Body.write_body (Request.write_body writer) body)
    (Request.make ~encoding ~meth ~headers ~absolute_form uri)
    oc
  >>= fun () -> Lwt_io.flush oc

(* [receive ic] is the head of the response read on [ic], failed with the
   exceptions of cohttp's own client. *)
let receive ic =
  Response.read ic >>= function
  | `Ok response -> Lwt.return response
  | `Eof -> Lwt.fail Cohttp_lwt_unix.Connection.Retry
  | `Invalid reason ->
      Lwt.fail (Failure ("Cohttp_lwt failed to read response: " ^ reason))

(* [response_head ~sent ic] is the head of the response read on [ic], or the
   failure of [sent], the sending of the request, if it comes first. The
   response may come before the request is sent, which then goes on. *)
let response_head ~sent ic =
  Lwt.pick
    [ receive ic
    ; ( Lwt.protected sent >>= fun () ->
        (* Pending until [receive ic] resolves and cancels it. *)
        fst (Lwt.task ())
      )
    ]

let call
    ?(ctx = Lazy.force Net.default_ctx)
    ?interrupted
    ?(headers = Cohttp.Header.init ())
    ?(body = `Empty)
    ?(absolute_form = false)
    meth
    uri =
  (* Not with cohttp's Connection: when reading a response fails, as when the
     target resets the connection, the call never resolves and the connection
     is not closed (cohttp-lwt 6.3). Here, every failure rejects the promise
     and closes the connection. *)
  Net.resolve ~ctx uri >>= Net.connect_endp ~ctx >>= fun (_, ic, oc) ->
  let close () =
    (* Without flushing [oc] first, as [Lwt_io.close] would do: a request that
       the target does not read would keep the connection open. *)
    Net.close_in ic;
    Lwt.dont_wait
      (fun () -> Lwt_io.abort oc)
      (fun exn ->
        Logs.warn ~src:section (fun fmt ->
            fmt "Cannot close the connection to %s: %s" (server uri)
              (Printexc.to_string exn)
        )
      )
  in
  Lwt.catch
    (fun () ->
      let sent = send oc ~headers ~body ~absolute_form meth uri in
      Lwt.on_failure sent (fun exn ->
          Logs.debug ~src:section (fun fmt ->
              fmt "Request to %s not sent: %s" (server uri)
                (Printexc.to_string exn)
          )
      );
      response_head ~sent ic
    )
    (fun exn -> close (); Lwt.reraise exn)
  >|= fun response ->
  let body =
    match meth, Response.has_body response with
    | `HEAD, _ | _, `No -> `Empty
    | _, (`Yes | `Unknown) ->
        `Stream
          (Cohttp_lwt.Body.create_stream
             (fun reader ->
               (* The stream does not end on a failure, so neither would the
                  connection. *)
               Lwt.catch
                 (fun () -> Response.read_body_chunk reader)
                 (fun exn -> close (); Lwt.reraise exn)
             )
             (Response.make_body_reader response ic)
          )
  in
  ( match body with
  | `Stream stream ->
      let finished =
        match interrupted with
        | None -> Lwt_stream.closed stream
        | Some interrupted ->
            (* [Lwt.choose] removes its callback from the promise that does
               not resolve, so that they do not pile up on [interrupted],
               which may stay pending for long. *)
            Lwt.choose [Lwt_stream.closed stream; interrupted]
      in
      Lwt.on_termination finished close
  | `Empty -> close ()
  );
  ( response
  , body
  , fun () ->
      close ();
      Cohttp_lwt.Body.drain_body body )

let install () =
  Cohttp_lwt_unix.Client.set_cache
    (fun ?headers ?body ?absolute_form meth uri ->
      call ?headers ?body ?absolute_form meth uri >|= fun (response, body, _) ->
      response, body
  )
