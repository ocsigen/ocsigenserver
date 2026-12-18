(* A server that answers every request, whatever its method, with file.txt,
   by [Ocsigen.Response.respond_file ~request]. Under /as-get, the method of
   the request is first changed to GET, as Eliom does for a HEAD request. *)

let file _vh _config_info _path = function
  | Ocsigen.Extensions.Req_found _ ->
      Lwt.return Ocsigen.Extensions.Ext_do_nothing
  | Ocsigen.Extensions.Req_not_found (_, {Ocsigen.Extensions.request_info; _})
    ->
      let request =
        match Ocsigen.Request.path request_info with
        | "as-get" :: _ -> Ocsigen.Request.update ~meth:`GET request_info
        | _ -> request_info
      in
      Lwt.return
        (Ocsigen.Extensions.Ext_found
           (fun () -> Ocsigen.Response.respond_file ~request "file.txt")
        )

let () =
  Ocsigen.Server.start
    ~ports:[`Unix "./local.sock", 0]
    ~logdir:"log" ~uploaddir:None ~command_pipe:"local.cmd"
    [Ocsigen.Server.host [file]]
