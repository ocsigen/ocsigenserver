(* Tests of the errors of [Ocsigen.Multipart.post_params]: a malformed body is
   a bad request, whose reason is logged, and the file of the part being read
   is closed, whatever the error. *)

open Lwt.Infix

exception Read_failed

let () =
  Printexc.register_printer (function
    | Read_failed -> Some "Read_failed"
    | Ocsigen_base.Lib.Ocsigen_Bad_Request -> Some "Bad request"
    | Ocsigen_base.Lib.Ocsigen_Request_too_long -> Some "Too long"
    | _ -> None
  )

(* The number of descriptors open, among the first ones. *)
let open_descriptors () =
  let fds = List.init 20 (fun _ -> Unix.dup Unix.stdin) in
  let highest = List.fold_left max Unix.stdin fds in
  List.iter Unix.close fds; highest

let decode ?(upload_dir = Some ".") ?max_size ?(boundary = "B") body =
  let files = ref [] in
  let content_type = ("multipart", "form-data"), ["boundary", boundary] in
  let before = open_descriptors () in
  let result =
    match
      Ocsigen.Multipart.post_params ~content_type
        ~on_file:(fun f -> files := f :: !files)
        body
    with
    | None -> "not form data"
    | Some decode ->
        Lwt_main.run
          (Lwt.catch
             (fun () ->
               decode upload_dir max_size >|= fun (params, files) ->
               Printf.sprintf "%d parameters, %d files" (List.length params)
                 (List.length files)
             )
             (fun e -> Lwt.return (Printexc.to_string e))
          )
  in
  let closed = open_descriptors () = before in
  Printf.printf "%s, %d created%s\n" result (List.length !files)
    (if closed then "" else ", NOT CLOSED");
  List.iter Sys.remove !files

let show ?upload_dir ?max_size ?boundary body =
  Printf.printf "%S\n%!" body;
  decode ?upload_dir ?max_size ?boundary (Cohttp_lwt.Body.of_string body)

let file = "--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"f\""

let () =
  Logs.set_reporter (Logs.format_reporter ~dst:Format.std_formatter ());
  Logs.Src.set_level Ocsigen.Multipart.section (Some Logs.Warning);
  show (file ^ "\r\n\r\nx\r\n--B--\r\n");
  show ~max_size:3L (file ^ "\r\n\r\nabc\r\n--B--\r\n");
  show ~max_size:3L (file ^ "\r\n\r\nabcd\r\n--B--\r\n");
  show ~upload_dir:None (file ^ "\r\n\r\nx\r\n--B--\r\n");
  print_endline "A body whose reading fails, in a file:";
  let sent = ref false in
  decode
    (Cohttp_lwt.Body.of_stream
       (Lwt_stream.from (fun () ->
            if !sent
            then Lwt.fail Read_failed
            else (
              sent := true;
              Lwt.return_some (file ^ "\r\n\r\nabc")
            )
        )
       )
    );
  Logs.Src.set_level Ocsigen.Multipart.section (Some Logs.Info);
  show "--B\r\nfoo\r\n\r\nx\r\n--B--\r\n";
  show "--B\r\n Content-Disposition: form-data\r\n\r\nx\r\n--B--\r\n";
  show "--B";
  show "--Bx";
  show "no boundary\r\n";
  show "--B\r\nContent-Disposition: form-data; name=\"f\"\r\n\r\nx";
  show "--B\nContent-Disposition: form-data; name=\"f\"\n\nx\n--B--\n";
  show ~boundary:"\n" "x"
