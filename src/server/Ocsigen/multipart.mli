val section : Logs.src

exception Too_many_parameters
(** Decoding a request body fails with [Too_many_parameters] when it has too
    many parameters (see {!post_params}). *)

val scan_multipart_body_from_stream :
     ?max_size:Int64.t
  -> ?max_parts:int
  -> boundary:string
  -> create:((string * string) list -> 'a)
  -> add:('a -> string -> unit Lwt.t)
  -> stop:(int64 -> 'a -> 'b Lwt.t)
  -> string Ocsigen_base.Ocsigen_stream.stream
  -> unit Lwt.t
(** [scan_multipart_body_from_stream ~boundary ~create ~add ~stop s] decodes
    the multipart body [s]. With [max_parts], a body of more parts fails with
    {!Too_many_parameters} as soon as the part beyond the limit starts, before
    its header is read. *)

type content_type = (string * string) * (string * string) list

type file_info =
  { tmp_filename : string
  ; filesize : int64
  ; raw_original_filename : string
  ; file_content_type : content_type option
  }

type post_data = (string * string) list * (string * file_info) list

val post_params :
     content_type:content_type
  -> on_file:(string -> unit)
  -> Cohttp_lwt.Body.t
  -> (string option -> Int64.t option -> post_data Lwt.t) option
(** [post_params ~content_type ~on_file body] is the function that decodes
    [body], if [content_type] is a form encoding. The returned function takes
    the directory where to store the uploaded files ([None] forbids uploads)
    and their maximum size. It calls [on_file] with the name of each file it
    creates, which the caller removes once it no longer needs it. The
    parameters and the files are in the order of the body. A body with more
    parameters than {!Config.get_maxrequestbodyparams} (the fields and files
    of a multipart/form-data body together, or the parameters of an
    application/x-www-form-urlencoded one) fails with {!Too_many_parameters}.
    A urlencoded body is counted before it is decoded. *)

val parse_content_type : string -> content_type option
(** [parse_content_type s] is the media type and the parameters of the
    Content-Type header value [s], or [None] if it has no media type. The
    names of the parameters are in lowercase, and their values without quotes
    or escapes. Malformed parameters are ignored. *)
