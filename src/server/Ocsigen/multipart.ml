open Lwt.Infix
module Parser = Navette_kit.Multipart.Parser

let section = Logs.Src.create "ocsigen:server:multipart"

exception Ocsigen_upload_forbidden

(* [reject_body reason] logs why a multipart body is rejected, and fails with
   [Ocsigen_Bad_Request], which the client gets as a 400. *)
let reject_body reason =
  Logs.info ~src:section (fun fmt -> fmt "Multipart body rejected: %s" reason);
  Lwt.fail Ocsigen_base.Lib.Ocsigen_Bad_Request

(* [get_boundary ctparams] is the boundary in the parameters [ctparams] of a
   multipart Content-Type. It has 1 to 70 characters (RFC 2046). *)
let get_boundary ctparams =
  match List.assoc_opt "boundary" ctparams with
  | None -> reject_body "its Content-Type has no boundary"
  | Some "" -> reject_body "its boundary is empty"
  | Some boundary when String.length boundary > 70 ->
      reject_body "its boundary is longer than 70 characters"
  | Some boundary -> Lwt.return boundary

let counter =
  let c = ref (Random.int 1000000) in
  fun () ->
    c := !c + 1;
    !c

(* [header_params s] is [(v, params)], where [v] is the media type at the start
   of the Content-Type [s], and [params] the list of the parameters that follow
   it (RFC 2045), with their names in lowercase, or [None] if they are
   malformed. Spaces may surround "=" and ";", a trailing ";" is ignored, and a
   value is a token or a quoted string. An unquoted value may also contain "=",
   although RFC 2045 requires quotes then, so that a boundary such as ==a=b is
   accepted as it always was. In a quoted string, \" and \\ stand for " and \;
   any other backslash is kept. *)
let header_params s =
  let len = String.length s in
  (* [scan p i] is the first position from [i] whose character does not
     satisfy [p], or [len]. *)
  let rec scan p i = if i < len && p s.[i] then scan p (i + 1) else i in
  let is_space c = c = ' ' || c = '\t' in
  let is_token c = not (is_space c || c = '=' || c = ';' || c = '"') in
  (* [quoted i] reads a quoted string whose first character is at [i]. *)
  let quoted i =
    let b = Buffer.create 16 in
    let rec loop j =
      if j >= len
      then None
      else
        match s.[j] with
        | '"' -> Some (Buffer.contents b, j + 1)
        | '\\' when j + 1 < len && (s.[j + 1] = '"' || s.[j + 1] = '\\') ->
            Buffer.add_char b s.[j + 1];
            loop (j + 2)
        | c ->
            Buffer.add_char b c;
            loop (j + 1)
    in
    loop i
  in
  let value i =
    if i < len && s.[i] = '"'
    then quoted (i + 1)
    else
      let j = scan (fun c -> is_token c || c = '=') i in
      if j = i then None else Some (String.sub s i (j - i), j)
  in
  let rec params acc i =
    let i = scan is_space i in
    if i = len
    then Some (List.rev acc)
    else if s.[i] <> ';'
    then None
    else
      let i = scan is_space (i + 1) in
      if i = len
      then Some (List.rev acc)
      else
        let j = scan is_token i in
        let k = scan is_space j in
        if j = i || k = len || s.[k] <> '='
        then None
        else
          let name = String.lowercase_ascii (String.sub s i (j - i)) in
          match value (scan is_space (k + 1)) with
          | Some (v, next) -> params ((name, v) :: acc) next
          | None -> None
  in
  let start = scan is_space 0 in
  let stop = scan is_token start in
  String.sub s start (stop - start), params [] stop

let parse_content_type s =
  let media_type, params = header_params s in
  match String.index_opt media_type '/' with
  | None -> None
  | Some i ->
      let typ = String.sub media_type 0 i
      and subtype =
        String.sub media_type (i + 1) (String.length media_type - i - 1)
      in
      (* Malformed parameters are ignored *)
      Some ((typ, subtype), Option.value params ~default:[])

type content_type = (string * string) * (string * string) list

type file_info =
  { tmp_filename : string
  ; filesize : int64
  ; raw_original_filename : string
  ; file_content_type : ((string * string) * (string * string) list) option
  }

type post_data = (string * string) list * (string * file_info) list

let post_params_form_urlencoded body_gen _ _ =
  Lwt.catch
    (fun () ->
      let body = Ocsigen_base.Ocsigen_stream.get body_gen in
      (* BY, adapted from a previous comment. Should this stream be
          consumed in case of error? *)
      Ocsigen_base.Ocsigen_stream.string_of_stream
        (Config.get_maxrequestbodysizeinmemory ())
        body
      >>= fun r ->
      let r = Ocsigen_base.Lib.Url.fixup_url_string r in
      let l =
        Uri.query_of_encoded r
        |> List.map (fun (s, l) -> List.map (fun v -> s, v) l)
        |> List.concat
      in
      Lwt.return (l, [])
    )
    (function
      | Ocsigen_base.Ocsigen_stream.String_too_large ->
          Lwt.fail Ocsigen_base.Lib.Input_is_too_large
      | e -> Lwt.fail e
      )

(* Where the data of a part goes. *)
type destination =
  | Param of Buffer.t
  | File of
      { tmp_filename : string
      ; raw_original_filename : string
      ; file_content_type : content_type option
      ; fd : Unix.file_descr
      }

let post_params_multipart_form_data ~on_file ctparams body upload_dir max_size =
  get_boundary ctparams >>= fun boundary ->
  let params = ref [] and files = ref [] in
  let create {Parser.filename; content_type; name = _} =
    match filename, upload_dir with
    | None, _ -> Param (Buffer.create 1024)
    | Some _, None -> raise Ocsigen_upload_forbidden
    | Some raw_original_filename, Some dname ->
        let tmp_filename =
          Printf.sprintf "%s/%f-%d" dname (Unix.gettimeofday ()) (counter ())
        in
        let fd =
          Unix.openfile tmp_filename
            [Unix.O_CREAT; Unix.O_TRUNC; Unix.O_WRONLY; Unix.O_NONBLOCK]
            0o666
        in
        Logs.info ~src:section (fun fmt ->
            fmt "%s" ("Upload file opened: " ^ tmp_filename)
        );
        on_file tmp_filename;
        File
          { tmp_filename
          ; raw_original_filename
          ; file_content_type = Option.bind content_type parse_content_type
          ; fd
          }
  and add destination s =
    match destination with
    | Param buffer -> Buffer.add_string buffer s; Lwt.return_unit
    | File {fd; _} ->
        let rec write pos =
          let length = String.length s - pos in
          let written = Unix.write_substring fd s pos length in
          Lwt.pause () >>= fun () ->
          if written < length then write (pos + written) else Lwt.return_unit
        in
        write 0
  and finish name filesize = function
    | Param buffer -> params := (name, Buffer.contents buffer) :: !params
    | File {tmp_filename; raw_original_filename; file_content_type; fd} ->
        Unix.close fd;
        files :=
          ( name
          , {tmp_filename; filesize; raw_original_filename; file_content_type}
          )
          :: !files
  in
  (* The part being read, with its name and its size so far. It is forgotten
     before its file is closed, so that a file is never closed twice: its
     descriptor may have been reused in the meantime. *)
  let current = ref None in
  let on_event event =
    match event, !current with
    | Parser.Part header, _ ->
        current := Some (header.Parser.name, create header, 0L);
        Lwt.return_unit
    | Parser.Data s, Some (name, destination, size) -> (
        let size = Int64.add size (Int64.of_int (String.length s)) in
        match max_size with
        | Some max_size when Int64.compare size max_size > 0 ->
            Lwt.fail Ocsigen_base.Lib.Ocsigen_Request_too_long
        | Some _ | None ->
            current := Some (name, destination, size);
            add destination s
      )
    | Parser.Part_end, Some (name, destination, size) ->
        current := None;
        finish name size destination;
        Lwt.return_unit
    | (Parser.Data _ | Parser.Part_end), None -> Lwt.return_unit
  in
  let close_current () =
    match !current with
    | Some (_, File {fd; _}, _) -> (
        current := None;
        try Unix.close fd
        with Unix.Unix_error _ as e ->
          Logs.warn ~src:section (fun fmt ->
              fmt "Error while closing a part, after another error: %s"
                (Printexc.to_string e)
          )
      )
    | Some (_, Param _, _) | None -> ()
  in
  match Parser.create ~boundary () with
  | exception Invalid_argument _ -> reject_body "its boundary is not valid"
  | parser ->
      Lwt.catch
        (fun () ->
          (* The body is read to its end, past the closing boundary. *)
          Lwt_stream.iter_s
            (fun chunk ->
              match Parser.feed parser chunk with
              | Ok events -> Lwt_list.iter_s on_event events
              | Error reason -> reject_body reason
            )
            (Cohttp_lwt.Body.to_stream body)
          >>= fun () ->
          match Parser.finish parser with
          | Ok () -> Lwt.return (List.rev !params, List.rev !files)
          | Error reason -> reject_body reason
        )
        (fun e -> close_current (); Lwt.fail e)

let post_params ~content_type ~on_file body =
  let (ct, cst), ctparams = content_type in
  match String.lowercase_ascii ct, String.lowercase_ascii cst with
  | "application", "x-www-form-urlencoded" ->
      Some
        (body |> Ocsigen_base.Ocsigen_stream.of_cohttp_body
       |> post_params_form_urlencoded
        )
  | "multipart", "form-data" ->
      Some (post_params_multipart_form_data ~on_file ctparams body)
  | _ -> None
