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

(* [within timeout f] is [f ()], failed with [Lwt_unix.Timeout] if it has not
   resolved after [timeout] seconds, if any. *)
let within timeout f =
  match timeout with
  | Some timeout -> Lwt_unix.with_timeout timeout f
  | None -> f ()

(* [send ?timeout oc ~headers ~body ~absolute_form meth uri] writes the request
   on [oc]. Each write fails with [Lwt_unix.Timeout] if the target does not
   take it within [timeout] seconds: the head, each part of the body, which is
   not counted while it is awaited, and the end. As in cohttp, the body is
   framed according to [headers], or else to [body]: chunked for a stream. *)
let send ?timeout oc ~headers ~body ~absolute_form meth uri =
  let encoding =
    match Cohttp.Header.get_transfer_encoding headers with
    | Cohttp.Transfer.Unknown -> Cohttp_lwt.Body.transfer_encoding body
    | encoding -> encoding
  in
  let head_written, head_writer = Lwt.wait () in
  let written =
    Request.write ~flush:false
      (fun writer ->
        Lwt.wakeup_later head_writer ();
        Cohttp_lwt.Body.write_body
          (fun chunk ->
            within timeout (fun () -> Request.write_body writer chunk)
          )
          body
        >>= fun () ->
        (* So that what [Request.write] writes after the body, at most the
           end of a chunked body, goes into an empty buffer, without waiting
           for the target. *)
        within timeout (fun () -> Lwt_io.flush oc
        )
      )
      (Request.make ~encoding ~meth ~headers ~absolute_form uri)
      oc
  in
  within timeout (fun () -> Lwt.choose [head_written; written]) >>= fun () ->
  written >>= fun () -> within timeout (fun () -> Lwt_io.flush oc)

(* [receive ic] is the head of the final response read on [ic], after the
   interim ones (1xx), such as 100 Continue or 103 Early Hints, which are
   skipped. 101 Switching Protocols is final. It fails with the exceptions of
   cohttp's own client. *)
let rec receive ic =
  Response.read ic >>= function
  | `Ok response -> (
    match Response.status response with
    | `Switching_protocols -> Lwt.return response
    | status when Cohttp.Code.(is_informational (code_of_status status)) ->
        receive ic
    | _ -> Lwt.return response
  )
  | `Eof -> Lwt.fail Cohttp_lwt_unix.Connection.Retry
  | `Invalid reason ->
      Lwt.fail (Failure ("Cohttp_lwt failed to read response: " ^ reason))

(* [response_head ?timeout ~sent ic] is the head of the response read on [ic],
   or the failure of [sent], the sending of the request, if it comes first, or
   [Lwt_unix.Timeout] if the head has not come [timeout] seconds after the
   request is sent. The response may come before the request is sent, which
   then goes on. *)
let response_head ?timeout ~sent ic =
  Lwt.pick
    [ receive ic
    ; ( Lwt.protected sent >>= fun () ->
        (* Pending until [receive ic] resolves and cancels it, or the
           timeout. *)
        within timeout (fun () -> fst (Lwt.task ())
        )
      )
    ]

let call
    ?(ctx = Lazy.force Net.default_ctx)
    ?interrupted
    ?timeout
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
      let sent = send ?timeout oc ~headers ~body ~absolute_form meth uri in
      Lwt.on_failure sent (fun exn ->
          Logs.debug ~src:section (fun fmt ->
              fmt "Request to %s not sent: %s" (server uri)
                (Printexc.to_string exn)
          )
      );
      response_head ?timeout ~sent ic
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
