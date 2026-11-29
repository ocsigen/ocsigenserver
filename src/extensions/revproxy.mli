(** Revproxy: Forward a request to another Web server *)

(** If you want to use this extension with Ocsigen Server's configuration file,
    have a look at the {{!page-"revproxy"}manual page}.
    If you are using Ocsigen Server as a library, use the interface described
    here. Each of these functions behaves exactly as its configuration file
    counterpart.
*)

(**
This module belongs to ocamlfind package
   [ocsigenserver.ext.revproxy].
*)

(** Example of use. Forward all requests to a given directory to the
same directory of another server running locally on another port.
We are using it in combination with
{{!page-"outputfilter"}Outputfilter} to rewrite redirections.

{[
let _ =
   Ocsigen.Server.start
     [ Ocsigen.Server.host ~regexp:".*"
       [ Revproxy.run
           ~redirection:(Revproxy.create_redirection 
                           ~full_url:false
                           ~regexp:"(othersite/.* )"
                           ~keephost:true
                           "https://localhost:8123/\\1") 
           ()
        ; Outputfilter.run 
            ~mode:(`Rewrite (Ocsigen_http.Header.Name.location,
                             "http://localhost:8123/(.* )",
                             "http://my.publicaddress.org/\\1"))
            ()
 ]]
]}
 *)

val section : Logs.src

type redirection

val create_redirection :
     ?full_url:bool
  -> ?pipeline:bool
  -> ?keephost:bool
  -> regexp:string
  -> string
  -> redirection
(** [create_redirection ~regexp dest] forwards the requests whose URL
    ([full_url], the default) or path relative to the site, with the query
    string, matches [regexp] as a whole. Raises
    [Ocsigen.Extensions.Error_in_config_file] if [regexp] is not a valid
    regular expression. *)

val run : redirection:redirection -> unit -> Ocsigen.Server.instruction
(** [run ~redirection ()] makes it possible to use this extension without
    configuration file.  *)
