(* Unit tests for [Ocsigen.Multipart]. [scan_multipart_body_from_stream]: the
   [stop] function of a part, which closes its file, is called once, even when
   it fails, and the first error is the one reported. [Stop_failed n] is the
   failure of the [n]th call to [stop]. A failure of [stop] after another
   error is logged. A malformed body is a bad request, and the reason is
   logged. [post_params]: a body with many parts is decoded in linear time,
   keeping their order, and the search for the boundary is compiled once for
   all the parts; parts that are all received already are decoded on a small
   stack; a body with more parameters than <maxrequestbodyparams> is refused,
   a multipart one before the part beyond the limit creates a file, and the
   parameters of a urlencoded one are counted before it is decoded. *)

module S = Ocsigen_base.Ocsigen_stream

exception Add_failed
exception Stop_failed of int

let () =
  Printexc.register_printer (function
    | Add_failed -> Some "Add_failed"
    | Stop_failed n -> Some (Printf.sprintf "Stop_failed %d" n)
    | Ocsigen_base.Lib.Ocsigen_Bad_Request -> Some "Bad request"
    | Ocsigen.Multipart.Too_many_parameters -> Some "Too_many_parameters"
    | _ -> None
  )

let body =
  "--B\r\nContent-Disposition: form-data; name=\"f\"\r\n\r\nx\r\n--B--\r\n"

(* [scan ~add ~stop body] is "ok" if [body] is decoded, or the error. *)
let scan ~add ~stop body =
  Lwt_main.run
    (Lwt.catch
       (fun () ->
         Lwt.map
           (fun () -> "ok")
           (Ocsigen.Multipart.scan_multipart_body_from_stream ~boundary:"B"
              ~create:(fun _ -> ())
              ~add ~stop
              (S.get (S.of_string body))
           )
       )
       (fun e -> Lwt.return (Printexc.to_string e))
    )

let show ~add_fails ~stop_fails =
  let calls = ref 0 in
  let add () _ = if add_fails then Lwt.fail Add_failed else Lwt.return () in
  let stop _ () =
    incr calls;
    if stop_fails then Lwt.fail (Stop_failed !calls) else Lwt.return ()
  in
  let result = scan ~add ~stop body in
  Printf.printf "add %s, stop %s -> %s, stop called %d time(s)\n"
    (if add_fails then "fails" else "succeeds")
    (if stop_fails then "fails" else "succeeds")
    result !calls

let show_malformed body =
  let result =
    scan ~add:(fun () _ -> Lwt.return ()) ~stop:(fun _ () -> Lwt.return ()) body
  in
  Printf.printf "%S -> %s\n" body result

(* [post_params] decodes a body with many parts, in their order, with
   repeated names, and an amount of work linear in their number: it used to
   append each part at the end of the list of the previous ones. The work is
   measured by the memory allocated, which unlike the time does not depend on
   the load of the machine. Every [file_every]th part is a file. *)

let file_every = 1000
let is_file i = i mod file_every = file_every - 1
let param_name i = Printf.sprintf "p%d" (i mod 7)
let file_name i = Printf.sprintf "file%d" i

(* [many_parts_body ?files n] is a body of [n] parts, of which every
   [file_every]th is a file if [files] (the default). *)
let many_parts_body ?(files = true) n =
  let b = Buffer.create (n * 64) in
  for i = 0 to n - 1 do
    if files && is_file i
    then
      Printf.bprintf b
        "--B\r\n\
         Content-Disposition: form-data; name=\"f\"; filename=\"%s\"\r\n\
         \r\n\
         %d\r\n"
        (file_name i) i
    else
      Printf.bprintf b
        "--B\r\nContent-Disposition: form-data; name=\"%s\"\r\n\r\n%d\r\n"
        (param_name i) i
  done;
  Buffer.add_string b "--B--\r\n";
  Buffer.contents b

(* [chunks s] is [s] cut in pieces of 4096 bytes, as the server receives a
   body. *)
let chunks s =
  let size = 4096 in
  let len = String.length s in
  List.init
    ((len + size - 1) / size)
    (fun i -> String.sub s (i * size) (min size (len - (i * size))))

let upload_dir = "uploads"

(* [decode ?files n] is the post data of [many_parts_body ?files n], and the
   number of bytes allocated to decode it. *)
let decode ?files n =
  let body =
    Cohttp_lwt.Body.of_stream
      (Lwt_stream.of_list (chunks (many_parts_body ?files n)))
  in
  let uploaded = ref [] in
  match
    Ocsigen.Multipart.post_params
      ~content_type:(("multipart", "form-data"), ["boundary", "B"])
      ~on_file:(fun f -> uploaded := f :: !uploaded)
      body
  with
  | None -> failwith "multipart/form-data not decoded"
  | Some decode_body ->
      let before = Gc.allocated_bytes () in
      let post_data =
        Fun.protect
          ~finally:(fun () -> List.iter Sys.remove !uploaded)
          (fun () -> Lwt_main.run (decode_body (Some upload_dir) None))
      in
      post_data, Gc.allocated_bytes () -. before

let check_many_parts n =
  let (params, files), allocated = decode n in
  let parts = List.init n Fun.id in
  let expected_params =
    List.filter_map
      (fun i -> if is_file i then None else Some (param_name i, string_of_int i))
      parts
  and expected_files =
    List.filter_map
      (fun i -> if is_file i then Some ("f", file_name i) else None)
      parts
  in
  let files =
    List.map
      (fun (name, {Ocsigen.Multipart.raw_original_filename; _}) ->
        name, raw_original_filename
      )
      files
  in
  Printf.printf "%d parts: %d parameters and %d files, %s\n" n
    (List.length params) (List.length files)
    ( if params = expected_params && files = expected_files
      then "as expected"
      else "NOT as expected"
    );
  allocated

(* [show_small_stack ()] decodes a body of many parts that are all received
   already, so that nothing waits, on a stack of 32,768 words. The stack used
   to grow with the number of parts. The body has no files, as each one makes
   the decoding wait, which empties the stack. With OCaml 4, [Gc.set] does not
   limit the stack of native code, so this test only detects a much deeper
   stack there. It runs before the other tests: a stack never shrinks, and its
   limit is checked only when it grows. *)
let show_small_stack () =
  let n = 100_000 in
  let control = Gc.get () in
  let result =
    Fun.protect
      ~finally:(fun () -> Gc.set control)
      (fun () ->
        Gc.set {control with stack_limit = 32_768};
        match decode ~files:false n with
        | (params, files), _ ->
            Printf.sprintf "%d parameters and %d files" (List.length params)
              (List.length files)
        | exception Stack_overflow -> "stack overflow"
      )
  in
  Printf.printf "%d parts on a small stack: %s\n" n result

(* [with_upload_dir f] runs [f] with the directory [upload_dir] created. *)
let with_upload_dir f =
  Sys.mkdir upload_dir 0o700;
  Fun.protect ~finally:(fun () -> Sys.rmdir upload_dir) f

(* [decode_limited content_type body max] decodes [body] with at most [max]
   parameters: the number of parameters and files it gives, or the error, and
   the number of files created. *)
let decode_limited content_type body max =
  Ocsigen.Config.set_maxrequestbodyparams (Some max);
  let uploaded = ref [] in
  match
    Ocsigen.Multipart.post_params ~content_type
      ~on_file:(fun f -> uploaded := f :: !uploaded)
      (Cohttp_lwt.Body.of_string body)
  with
  | None -> failwith "body not decoded"
  | Some decode_body ->
      let result =
        Fun.protect
          ~finally:(fun () -> List.iter Sys.remove !uploaded)
          (fun () ->
            Lwt_main.run
              (Lwt.catch
                 (fun () ->
                   Lwt.map
                     (fun (params, files) ->
                       Printf.sprintf "%d parameters and %d files"
                         (List.length params) (List.length files)
                     )
                     (decode_body (Some upload_dir) None)
                 )
                 (fun e -> Lwt.return (Printexc.to_string e))
              )
          )
      in
      Printf.sprintf "%s, %d file(s) created" result (List.length !uploaded)

(* A multipart body of 4 parts, a field and a file alternately, is decoded
   with a limit of 4 parameters. With a limit of 3, it is refused after the
   file of the second part is created, and before the one of the fourth. *)
let show_multipart_limit () =
  let part i =
    if i mod 2 = 0
    then
      Printf.sprintf
        "--B\r\nContent-Disposition: form-data; name=\"p%d\"\r\n\r\n%d\r\n" i i
    else
      Printf.sprintf
        "--B\r\n\
         Content-Disposition: form-data; name=\"f\"; filename=\"%d\"\r\n\
         \r\n\
         %d\r\n"
        i i
  in
  let body = String.concat "" (List.init 4 part) ^ "--B--\r\n" in
  with_upload_dir (fun () ->
      List.iter
        (fun max ->
          Printf.printf "4 multipart parts, at most %d -> %s\n" max
            (decode_limited
               (("multipart", "form-data"), ["boundary", "B"])
               body max
            )
        )
        [4; 3; 0]
  )

(* The parameters of a urlencoded body are counted as [Uri.query_of_encoded]
   splits it: at each "&", and at each "," after the first "=". A piece without
   "=" counts too, although it gives no parameter. Each body is decoded with a
   limit of the number [n] of its parameters, and refused with one less. *)
let show_urlencoded_limit () =
  let content_type = ("application", "x-www-form-urlencoded"), [] in
  List.iter
    (fun (body, n) ->
      List.iter
        (fun max ->
          Printf.printf "%S, at most %d -> %s\n" body max
            (decode_limited content_type body max)
        )
        (if n > 0 then [n; n - 1] else [n])
    )
    [ "a=1&b=2&c=3", 3
    ; "a=1,2&b=,&c=,x,", 7
    ; "a&b=1&&=2&c&d=e=f,g", 7
    ; "a,b", 1
    ; "&&&", 4
    ; "", 0
    ]

let show_many_parts () =
  with_upload_dir (fun () ->
      let small = 5_000 in
      let a_small = check_many_parts small in
      let a_large = check_many_parts (4 * small) in
      (* Linear: about 4 times as much. Quadratic: about 11 times. *)
      Printf.printf "4 times as many parts allocate %s\n"
        ( if a_large < 6. *. a_small
          then "less than 6 times as much"
          else Printf.sprintf "%.1f times as much" (a_large /. a_small)
        );
      (* The search for the delimiter used to be compiled again for each
         part, which made a part allocate about 40 KB. *)
      let per_part = a_large /. float (4 * small) in
      Printf.printf "A part allocates %s\n"
        ( if per_part < 20_000.
          then "less than 20 KB"
          else Printf.sprintf "%.0f bytes" per_part
        )
  )

let () =
  Logs.set_reporter (Logs.format_reporter ~dst:Format.std_formatter ());
  (* The bodies of the tests of the decoding time have many parameters. *)
  Ocsigen.Config.set_maxrequestbodyparams None;
  show_small_stack ();
  show ~add_fails:false ~stop_fails:false;
  show ~add_fails:false ~stop_fails:true;
  show ~add_fails:true ~stop_fails:false;
  show ~add_fails:true ~stop_fails:true;
  show_many_parts ();
  show_multipart_limit ();
  show_urlencoded_limit ();
  Logs.Src.set_level Ocsigen.Multipart.section (Some Logs.Info);
  show_malformed "--B\r\nfoo\r\n\r\nx\r\n--B--\r\n";
  show_malformed "--B\r\n Content-Disposition: form-data\r\n\r\nx\r\n--B--\r\n";
  show_malformed "--B";
  show_malformed "--Bx";
  show_malformed "no boundary\r\n";
  show_malformed "--B\r\nContent-Disposition: form-data; name=\"f\"\r\n\r\nx"
