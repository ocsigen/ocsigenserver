(** Redirectmod: HTTP redirections *)

(** If you want to use this extension with Ocsigen Server's configuration file,
    have a look at the {{!page-"redirectmod"}manual page}.
    If you are using Ocsigen Server as a library, use the interface described
    here. Each of these functions behaves exactly as its configuration file
    counterpart.
*)

(**
This module belongs to ocamlfind package
   [ocsigenserver.ext.redirectmod].
*)

(** Example of use:
{[
let _ =
   Ocsigen.Server.start
     [ Ocsigen.Server.host ~regexp:".*"
       [ Redirectmod.run
            ~redirection:
              (Redirectmod.create_redirection
                ~temporary:false ~full_url:false ~regexp:"^olddir/(.* )$"
                "https://blahblahblah.org/newdir/\\1")
              ()
       ; Staticmod.run ~dir:"static" ()
       ]
     ]
]}
 *)

val section : Logs.src

type redirection

val create_redirection :
  ?full_url:bool -> ?temporary:bool -> regexp:string -> string -> redirection
(** [create_redirection ~regexp dest] redirects the requests whose URL
    ([full_url], the default) or path relative to the site, with the query
    string, matches [regexp] as a whole. Raises
    [Ocsigen.Extensions.Error_in_config_file] if [regexp] is not a valid
    regular expression. *)

val run : redirection:redirection -> unit -> Ocsigen.Server.instruction
(** [run ~redirection ()] makes it possible to use this extension without
    configuration file.  *)
