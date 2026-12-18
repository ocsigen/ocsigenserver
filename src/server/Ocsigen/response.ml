open Cohttp
open Lwt.Syntax

module Body = struct
  (* TODO: Avoid copies by passing buffers directly. This API was choosen
     because it is closer to [Lwt_stream] which was used before. This type
     forces data to be copied from buffers (usually [bytes]) to immutable
     strings, which is unecessary. *)
  type t =
    { write : (string -> unit Lwt.t) -> unit Lwt.t
    ; encoding : Transfer.encoding
    ; release : unit -> unit Lwt.t
    }

  (* The body is dropped whatever happens: whoever drops it can do nothing
     about a failure, which is only logged. *)
  let release_logging_failure release =
    Lwt.catch release (fun exn ->
        Logs.warn (fun f ->
            f "Releasing the body of a response failed: %s"
              (Printexc.to_string exn)
        );
        Lwt.return_unit
    )

  let make ?release encoding write =
    let release =
      match release with
      | None -> fun () -> Lwt.return_unit
      | Some release ->
          (* Several parts of the server may drop the same response. *)
          let released = lazy (release_logging_failure release) in
          fun () -> Lazy.force released
    in
    {write; encoding; release}

  let empty = make (Fixed 0L) (fun _write -> Lwt.return_unit)

  let of_string s =
    make (Transfer.Fixed (Int64.of_int (String.length s))) (fun write -> write s)

  let of_cohttp ?release ~encoding body =
    let release =
      match release with
      | Some release -> release
      | None -> fun () -> Cohttp_lwt.Body.drain_body body
    in
    make ~release encoding (fun write -> Cohttp_lwt.Body.write_body write body)

  exception Too_short of {announced : int64; written : int64}
  exception Too_long of {announced : int64}

  let () =
    Printexc.register_printer (function
      | Too_short {announced; written} ->
          Some
            (Printf.sprintf "body ended after %Ld of the %Ld bytes announced"
               written announced
            )
      | Too_long {announced} ->
          Some
            (Printf.sprintf "body longer than the %Ld bytes announced" announced)
      | _ -> None
    )

  (* A body of fixed length is cut at its length, and fails if it does not
     have it, so that whoever writes it, the server or a body that wraps it,
     knows that the client cannot read it as announced. *)
  let write {write; encoding; _} send =
    match encoding with
    | Transfer.Chunked | Transfer.Unknown -> write send
    | Transfer.Fixed announced ->
        let written = ref 0L and too_long = ref false in
        let send s =
          let total = Int64.add !written (Int64.of_int (String.length s)) in
          if Int64.compare total announced > 0
          then (
            let rest = Int64.to_int (Int64.sub announced !written) in
            let* () = send (String.sub s 0 rest) in
            written := announced;
            too_long := true;
            Lwt.fail (Too_long {announced})
          )
          else (
            written := total;
            send s
          )
        in
        Lwt.try_bind
          (fun () -> write send)
          (fun () ->
            if !too_long
            then Lwt.fail (Too_long {announced})
            else if Int64.compare !written announced < 0
            then Lwt.fail (Too_short {announced; written = !written})
            else Lwt.return_unit
          )
          (fun exn ->
            if !too_long
            then Lwt.fail (Too_long {announced})
            else Lwt.reraise exn
          )

  let transfer_encoding {encoding; _} = encoding
  let release {release; _} = release ()
end

type t =
  {a_response : Response.t; a_body : Body.t; a_cookies : Ocsigen_cookie_map.t}

let remove_header_if_equal_to (resp : Response.t) header equals_to =
  match Header.get resp.headers header with
  | Some v when String.equal v equals_to ->
      {resp with headers = Header.remove resp.headers header}
  | _ -> resp

let make ?(body = Body.empty) ?(cookies = Ocsigen_cookie_map.empty) a_response =
  (* Remove the erroneous [transfer-encoding] set by default. *)
  (* TODO: Deprecate usages of [Cohttp.Response.t] exposed by this API. *)
  let a_response =
    remove_header_if_equal_to a_response "transfer-encoding" "chunked"
  in
  {a_response; a_body = body; a_cookies = cookies}

let respond ?headers ~status ?(body = Body.empty) () =
  let response = Response.make ~status ?headers () in
  make ~body response

let respond_string ?headers ~status ~body () =
  let response = Response.make ~status ?headers () in
  let body = Body.of_string body in
  make ~body response

let respond_error
    ?(headers = Header.init ()) ?(status = `Internal_server_error) ~body () =
  let headers =
    Header.add_unless_exists headers
      Ocsigen_http.Header.Name.(to_string content_type)
      "text/plain; charset=utf-8"
  in
  respond_string ~headers ~status ~body:("Error: " ^ body) ()

let respond_not_found ?uri () =
  let body =
    match uri with
    | None -> "Not found"
    | Some uri -> "Not found: " ^ Uri.to_string uri
  in
  respond_string ~status:`Not_found ~body ()

(* Weak entity-tag built from the file's modification time and size. *)
let weak_etag ~mtime ~size =
  Ocsigen_http.Header.Entity_tag.make ~weak:true
    (Printf.sprintf "%x-%x" mtime size)

(* Does the [If-Match] or [If-None-Match] header field written on the lines
   [values] match [etag], with the comparison [equal]? *)
let etag_matches ~equal values etag =
  match Ocsigen_http.Header.Entity_tag.parse_list values with
  | `Any -> true
  | `Tags tags -> List.exists (equal etag) tags

(* Parse a single byte-range request against the total [size] (RFC 9110 14).
   Returns the inclusive bounds [`Range (first, last)], [`Full] when there is no
   usable single range (absent, malformed or multi-range), or [`Unsatisfiable]. *)
let parse_range size value =
  match String.split_on_char '=' (String.trim value) with
  | ["bytes"; spec] when not (String.contains spec ',') -> (
    match String.split_on_char '-' (String.trim spec) with
    | [first; last] -> (
        let parse s =
          let s = String.trim s in
          if String.equal s "" then None else int_of_string_opt s
        in
        match parse first, parse last with
        | None, None -> `Full
        | Some first, None ->
            if first < size then `Range (first, size - 1) else `Unsatisfiable
        | None, Some suffix ->
            if suffix <= 0 || size = 0
            then `Unsatisfiable
            else `Range (max 0 (size - suffix), size - 1)
        | Some first, Some last ->
            let last = min last (size - 1) in
            if first <= last then `Range (first, last) else `Unsatisfiable
      )
    | _ -> `Full
  )
  | _ -> `Full

let respond_file
    ?headers
    ?(status = `OK)
    ?if_match
    ?if_unmodified_since
    ?if_none_match
    ?if_modified_since
    ?range
    ?if_range
    ?content_type
    fname =
  let exception Isnt_a_file in
  (* Copied from [cohttp-lwt-unix] and adapted to [Body]. *)
  Lwt.catch
    (fun () ->
      (* Check this isn't a directory first *)
      let* s = Lwt_unix.stat fname in
      if Unix.(s.st_kind <> S_REG)
      then raise Isnt_a_file
      else
        let size = s.Unix.st_size in
        let last_modified = Ocsigen_base.Lib.Date.to_string s.Unix.st_mtime in
        let etag = weak_etag ~mtime:(int_of_float s.Unix.st_mtime) ~size in
        (* Validators sent with [200], [206] and [304] responses (RFC 9110
            8.8). *)
        let add_validators h =
          Http.Header.add
            (Http.Header.add h "etag"
               (Ocsigen_http.Header.Entity_tag.to_string etag)
            )
            "last-modified" last_modified
        in
        let headers = Option.value headers ~default:(Http.Header.init ()) in
        (* A date that is not valid is ignored (RFC 9110 13.1.3 and
            13.1.4). *)
        let date field = Option.bind field Ocsigen_http.Header.Date.parse in
        (* The file is not modified since a date when its Last-Modified
            date, in whole seconds, is not after it. *)
        let not_modified_since since = Float.trunc s.Unix.st_mtime <= since in
        (* [If-Match], or else [If-Unmodified-Since], is evaluated first
            (RFC 9110 13.2.2). [If-Match] uses the strong comparison, which
            the weak entity-tag never passes: only "*" matches. *)
        let precondition_failed =
          match if_match with
          | Some im ->
              not
                (etag_matches ~equal:Ocsigen_http.Header.Entity_tag.strong_equal
                   im etag
                )
          | None -> (
            match date if_unmodified_since with
            | Some since -> not (not_modified_since since)
            | None -> false
          )
        in
        (* [If-None-Match] takes precedence over [If-Modified-Since]
            (RFC 9110 13.1.3). A date later than now is ignored, as Apache
            does: the file may change before that date, and the client would
            keep its stale copy. *)
        let not_modified =
          match if_none_match with
          | Some inm ->
              etag_matches ~equal:Ocsigen_http.Header.Entity_tag.weak_equal inm
                etag
          | None -> (
            match date if_modified_since with
            | Some since when since <= Unix.gettimeofday () ->
                not_modified_since since
            | Some _ | None -> false
          )
        in
        if precondition_failed
        then Lwt.return (respond ~headers ~status:`Precondition_failed ())
        else if not_modified
        then
          Lwt.return
            (respond ~headers:(add_validators headers) ~status:`Not_modified ())
        else
          (* A [Range] request is honoured only if [If-Range] (when present)
              matches the current validators. It calls for a strong comparison
              (RFC 9110 13.1.5): our entity-tag is weak, so it never matches,
              and the date matches only when Last-Modified is a strong
              validator, at least one second older than now (RFC 9110
              8.8.2.2): the file may have changed again within that second. *)
          let if_range_ok =
            match if_range with
            | None -> true
            | Some v ->
                String.equal (String.trim v) last_modified
                && Unix.gettimeofday () -. s.Unix.st_mtime >= 1.
          in
          let range =
            match range with
            | Some r when if_range_ok -> parse_range size r
            | _ -> `Full
          in
          let add_common h =
            add_validators (Http.Header.add h "accept-ranges" "bytes")
          in
          match range with
          | `Unsatisfiable ->
              let headers =
                Http.Header.add (add_common headers) "content-range"
                  (Printf.sprintf "bytes */%d" size)
              in
              Lwt.return
                (respond ~headers ~status:`Requested_range_not_satisfiable ())
          | (`Full | `Range _) as range ->
              let first, length, status, add_content_range =
                match range with
                | `Full -> 0, size, status, fun h -> h
                | `Range (first, last) ->
                    ( first
                    , last - first + 1
                    , `Partial_content
                    , fun h ->
                        Http.Header.add h "content-range"
                          (Printf.sprintf "bytes %d-%d/%d" first last size) )
              in
              let count = 16384 in
              let* ic =
                Lwt_io.open_file ~buffer:(Lwt_bytes.create count)
                  ~mode:Lwt_io.input fname
              in
              let encoding = Http.Transfer.Fixed (Int64.of_int length) in
              let close () =
                Lwt.catch
                  (fun () -> Lwt_io.close ic)
                  (fun e ->
                    Logs.warn (fun f ->
                        f "Closing channel failed: %s" (Printexc.to_string e)
                    );
                    Lwt.return_unit
                  )
              in
              let stream write =
                let send () =
                  let* () =
                    if first = 0
                    then Lwt.return_unit
                    else Lwt_io.set_position ic (Int64.of_int first)
                  in
                  let remaining = ref length in
                  let rec cat_loop () =
                    if !remaining <= 0
                    then Lwt.return_unit
                    else
                      let* buf = Lwt_io.read ~count:(min count !remaining) ic in
                      if String.equal buf ""
                      then Lwt.return_unit
                      else (
                        remaining := !remaining - String.length buf;
                        let* () = write buf in
                        cat_loop ()
                      )
                  in
                  cat_loop ()
                in
                (* A failure, to read the file or to send it, is left to the
                    writer of the body, which closes the connection; so is a
                    file that became shorter than the length announced. *)
                Lwt.finalize send close
              in
              (* Without its body, as for HEAD, the response still closes the
                  file. *)
              let body = Body.make ~release:close encoding stream in
              let mime_type =
                match content_type with
                | Some content_type -> content_type
                | None -> Magic_mime.lookup (Filename.basename fname)
              in
              let headers =
                add_content_range
                  (add_common
                     (Http.Header.add_unless_exists headers "content-type"
                        mime_type
                     )
                  )
              in
              Lwt.return (respond ~headers ~status ~body ())
    )
    (function
      | Unix.Unix_error (Unix.ENOENT, _, _) | Isnt_a_file ->
          Lwt.return (respond_not_found ())
      | exn -> Lwt.reraise exn
      )

let update ?response ?body ?cookies {a_response; a_body; a_cookies} =
  let a_response =
    match response with Some response -> response | None -> a_response
  in
  let a_body = match body with Some body -> body | None -> a_body
  and a_cookies =
    match cookies with Some cookies -> cookies | None -> a_cookies
  in
  {a_response; a_body; a_cookies}

let of_cohttp ?(cookies = Ocsigen_cookie_map.empty) ?release (a_response, body)
    =
  let encoding = Response.encoding a_response in
  let a_body = Body.of_cohttp ?release ~encoding body in
  {a_response; a_body; a_cookies = cookies}

(* The Secure attribute is written whatever the protocol of the connection:
   behind a proxy that terminates TLS, the server only sees HTTP. *)
let make_cookies_header path exp name c secure =
  Format.sprintf "%s=%s; path=/%s%s%s" name c
    (Ocsigen_base.Lib.Url.string_of_url_path ~encode:true path)
    (if secure then "; secure" else "")
    ( match exp with
    | Some s -> "; expires=" ^ Ocsigen_base.Lib.Date.to_string s
    | None -> ""
    )

let make_cookies_headers path t hds =
  Ocsigen_cookie_map.Map_inner.fold
    (fun name c h ->
      let open Ocsigen_cookie_map in
      let exp, v, secure =
        match c with
        | OUnset -> Some 0., "", false
        | OSet (t, v, secure) -> t, v, secure
      in
      Cohttp.Header.add h
        Ocsigen_http.Header.Name.(to_string set_cookie)
        (make_cookies_header path exp name v secure)
    )
    t hds

(* The framing that [headers] announce must be the one [to_response_expert]
   writes, that of the body. [Header.add_transfer_encoding] trusts the headers
   instead: it infers a fixed length from a Content-Range alone, so a chunked
   body with a Content-Range went out with neither chunking nor a length. The
   body is the only source of truth: a Content-Length set by the producer goes
   with chunking (RFC 9112 6.1), and is replaced by the length of a fixed-length
   body, as a wrong one would break the connection just the same. A response
   with a 1xx, 204 or 304 status has no body, and no framing headers (RFC 9110
   8.6, RFC 9112 6.1), and neither has a body delimited by the end of the
   connection (sent to an HTTP/1.0 client). If such a body has a
   Content-Range, cohttp takes it for a fixed length, but adds no
   Content-Length for it, and writes the body as it comes. *)
let set_framing status (encoding : Transfer.encoding) headers =
  if not (Http.Status.body_allowed status)
  then
    Header.remove (Header.remove headers "content-length") "transfer-encoding"
  else
    match encoding with
    | Chunked ->
        Header.replace
          (Header.remove headers "content-length")
          "transfer-encoding" "chunked"
    | Fixed length ->
        Header.replace
          (Header.remove headers "transfer-encoding")
          "content-length" (Int64.to_string length)
    | Unknown ->
        Header.remove
          (Header.remove headers "content-length")
          "transfer-encoding"

let to_cohttp_response ~encoding {a_response; a_cookies; _} =
  let headers =
    let add name value headers = Header.add_unless_exists headers name value in
    Response.headers a_response
    |> Ocsigen_cookie_map.Map_path.fold make_cookies_headers a_cookies
    |> add "server" Config.server_name
    |> add "date" (Ocsigen_base.Lib.Date.to_string (Unix.time ()))
    |> set_framing (Response.status a_response) encoding
  in
  {a_response with Response.headers}

let sends_body ~meth {a_response; _} =
  match meth with
  | `HEAD -> false
  | _ -> Http.Status.body_allowed (Response.status a_response)

(* The framing of the body on the wire, according to the HTTP version of the
   request. A body of unknown length is chunked for an HTTP/1.1 client, so that
   the connection can stay open. HTTP/1.0 has no chunked coding (RFC 9112 6.1):
   a chunked body goes to an HTTP/1.0 client as is, delimited by the end of the
   connection, as a body of unknown length. *)
let wire_encoding ~version {a_body; _} =
  match version, Body.transfer_encoding a_body with
  | `HTTP_1_1, (Transfer.Chunked | Transfer.Unknown) -> Transfer.Chunked
  | (`HTTP_1_0 | `Other _), (Transfer.Chunked | Transfer.Unknown) ->
      Transfer.Unknown
  | _, Transfer.Fixed length -> Transfer.Fixed length

type write_error = Client_error of exn | Body_error of exn

(* [write_checked send_raw body] writes [body] with [send_raw], and says
   whether the client got it as announced (see {!Body.write}). The client
   cannot tell a body of fixed length that ends early, or that failed, from the
   beginning of the next response. The connection is lost once writing to it
   fails, whatever the body does next. *)
let write_checked send_raw body =
  let client_error = ref None in
  let send s =
    Lwt.catch
      (fun () -> send_raw s)
      (fun exn ->
        if Option.is_none !client_error then client_error := Some exn;
        Lwt.reraise exn
      )
  in
  let result error =
    Lwt.return
      ( match !client_error with
      | Some exn -> Error (Client_error exn)
      | None -> error
      )
  in
  Lwt.try_bind
    (fun () -> Body.write body send)
    (fun () -> result (Ok ()))
    (fun exn -> result (Error (Body_error exn)))

(* The response to HEAD keeps the headers of the response to GET, framing
   included (RFC 9110 9.3.2), but a client reads no body after it: the bytes of
   one would be taken for the start of the next response on the connection. A
   body delimited by the end of the connection (to an HTTP/1.0 client) is
   announced with Connection: close, so that the server closes the connection
   after the body (not after a response to HEAD, which has no body). *)
let to_response_expert ~meth ~version t =
  let module R = Cohttp_lwt_unix.Response in
  let write_footer encoding oc =
    (* Copied from [cohttp/response.ml]. *)
    match encoding with
    | Transfer.Chunked -> Lwt_io.write oc "0\r\n\r\n"
    | Transfer.Fixed _ | Transfer.Unknown -> Lwt.return_unit
  in
  let encoding = wire_encoding ~version t in
  let res = to_cohttp_response ~encoding t in
  let res =
    match encoding with
    | Transfer.Unknown when sends_body ~meth t ->
        { res with
          Response.headers =
            Header.replace (Response.headers res) "connection" "close"
        }
    | Transfer.Unknown | Transfer.Chunked | Transfer.Fixed _ -> res
  in
  ( res
  , fun _ic oc ->
      if sends_body ~meth t
      then
        let writer = R.make_body_writer ~flush:false res oc in
        let* result = write_checked (R.write_body writer) t.a_body in
        match result with
        | Ok () ->
            Lwt.catch
              (fun () ->
                let+ () = write_footer encoding oc in
                Ok ()
              )
              (fun exn -> Lwt.return_error (Client_error exn))
        (* A chunked body that failed does not get its last chunk: the client
           sees that it is incomplete. *)
        | Error _ as error -> Lwt.return error
      else
        let+ () = Body.release t.a_body in
        Ok () )

let response t = t.a_response
let body t = t.a_body

let status {a_response = {Cohttp.Response.status; _}; _} =
  match status with
  | `Code _ -> failwith "FIXME: Cohttp.Code.status_code -> status"
  | #Cohttp.Code.status as a -> a

let set_status ({a_response; _} as a) status =
  { a with
    a_response =
      {a_response with Cohttp.Response.status :> Cohttp.Code.status_code}
  }

let cookies {a_cookies; _} = a_cookies

let add_cookies ({a_cookies; _} as a) cookies =
  if cookies = Ocsigen_cookie_map.empty
  then a
  else {a with a_cookies = Ocsigen_cookie_map.add_multi a_cookies cookies}

let header {a_response; _} id =
  let h = Cohttp.Response.headers a_response in
  Cohttp.Header.get h (Ocsigen_http.Header.Name.to_string id)

let header_multi {a_response; _} id =
  let h = Cohttp.Response.headers a_response in
  Cohttp.Header.get_multi h (Ocsigen_http.Header.Name.to_string id)

let add_header
    ({a_response = {Cohttp.Response.headers; _} as a_response; _} as a) id v =
  { a with
    a_response =
      { a_response with
        Cohttp.Response.headers =
          Cohttp.Header.add headers (Ocsigen_http.Header.Name.to_string id) v
      }
  }

let add_header_multi
    ({a_response = {Cohttp.Response.headers; _} as a_response; _} as a) id l =
  let id = Ocsigen_http.Header.Name.to_string id in
  let headers =
    List.fold_left (fun headers -> Cohttp.Header.add headers id) headers l
  in
  {a with a_response = {a_response with Cohttp.Response.headers}}

let replace_header
    ({a_response = {Cohttp.Response.headers; _} as a_response; _} as a) id v =
  { a with
    a_response =
      { a_response with
        Cohttp.Response.headers =
          Cohttp.Header.replace headers
            (Ocsigen_http.Header.Name.to_string id)
            v
      }
  }

let replace_headers ({a_response; _} as a) l =
  let headers =
    List.fold_left
      (fun headers (id, content) ->
        Cohttp.Header.replace headers
          (Ocsigen_http.Header.Name.to_string id)
          content
      )
      (Cohttp.Response.headers a_response)
      l
  in
  {a with a_response = {a_response with Cohttp.Response.headers}}

let remove_header ({a_response; _} as a) id =
  let headers = Cohttp.Response.headers a_response
  and id = Ocsigen_http.Header.Name.to_string id in
  let headers = Cohttp.Header.remove headers id in
  {a with a_response = {a_response with Cohttp.Response.headers}}
