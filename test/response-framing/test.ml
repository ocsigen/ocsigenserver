(* A server that answers each path with a response whose framing the headers
   alone would get wrong, or whose body does not have the length it announces.
   Deflatemod compresses them for the clients that ask for it. *)

let chunked = Ocsigen.Response.Body.make Cohttp.Transfer.Chunked
let fixed length = Ocsigen.Response.Body.make (Cohttp.Transfer.Fixed length)

(* A body that fails after its first bytes. *)
let failing write =
  Lwt.bind (write "fail") (fun () -> Lwt.fail_with "the body failed")

(* A file that becomes shorter once its response is made, as when it is
   truncated while it is sent. *)
let truncated_file () =
  let file = "truncated.txt" in
  Out_channel.with_open_bin file (fun oc -> output_string oc "0123456789");
  Lwt.map
    (fun response -> Unix.truncate file 4; response)
    (Ocsigen.Response.respond_file file)

let response path =
  let open Cohttp.Header in
  match path with
  | "range-chunked" ->
      Some
        (Ocsigen.Response.respond
           ~headers:(of_list ["content-range", "bytes 0-4/10"])
           ~status:`Partial_content
           ~body:(chunked (fun write -> write "01234"))
           ()
        )
  | "length-chunked" ->
      Some
        (Ocsigen.Response.respond
           ~headers:(of_list ["content-length", "99"])
           ~status:`OK
           ~body:(chunked (fun write -> write "hello"))
           ()
        )
  | "range-fixed" ->
      Some
        (Ocsigen.Response.respond
           ~headers:(of_list ["content-range", "bytes 5-9/10"])
           ~status:`Partial_content
           ~body:(Ocsigen.Response.Body.of_string "56789")
           ()
        )
  | "length-fixed" ->
      Some
        (Ocsigen.Response.respond
           ~headers:(of_list ["content-length", "99"])
           ~status:`OK
           ~body:(Ocsigen.Response.Body.of_string "world")
           ()
        )
  | "unknown-length" ->
      Some
        (Ocsigen.Response.respond
           ~headers:(of_list ["content-length", "99"])
           ~status:`OK
           ~body:
             (Ocsigen.Response.Body.make Cohttp.Transfer.Unknown (fun write ->
                  write "unknown"
              )
             )
           ()
        )
  | "short-fixed" ->
      Some
        (Ocsigen.Response.respond ~status:`OK
           ~body:(fixed 10L (fun write -> write "short"))
           ()
        )
  | "long-fixed" ->
      Some
        (Ocsigen.Response.respond ~status:`OK
           ~body:(fixed 4L (fun write -> write "too long"))
           ()
        )
  | "failing-fixed" ->
      Some (Ocsigen.Response.respond ~status:`OK ~body:(fixed 10L failing) ())
  | "failing-chunked" ->
      Some (Ocsigen.Response.respond ~status:`OK ~body:(chunked failing) ())
  | "no-content" -> Some (Ocsigen.Response.respond ~status:`No_content ())
  | "not-modified" ->
      Some
        (Ocsigen.Response.respond
           ~headers:(of_list ["content-length", "99"])
           ~status:`Not_modified ()
        )
  | _ -> None

let respond _vh _config_info _path = function
  | Ocsigen.Extensions.Req_not_found (_, {Ocsigen.Extensions.request_info; _})
    -> (
    match Ocsigen.Request.sub_path_string request_info with
    | "truncated-file" ->
        Lwt.return (Ocsigen.Extensions.Ext_found truncated_file)
    | path -> (
      match response path with
      | Some response ->
          Lwt.return
            (Ocsigen.Extensions.Ext_found (fun () -> Lwt.return response))
      | None -> Lwt.return (Ocsigen.Extensions.Ext_next `Not_found)
    )
  )
  | Ocsigen.Extensions.Req_found _ ->
      Lwt.return (Ocsigen.Extensions.Ext_next `Not_found)

let () =
  Ocsigen.Server.start
    ~ports:[`Unix "./local.sock", 0]
    ~logdir:"log" ~uploaddir:None ~usedefaulthostname:true
    ~command_pipe:"local.cmd"
    [Ocsigen.Server.host [respond; Deflatemod.run ~mode:(`All_but []) ()]]
