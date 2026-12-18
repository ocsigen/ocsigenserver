(** Rewrite: Change the request *)

(** If you want to use this extension with Ocsigen Server's configuration file, 
    have a look at the {{!page-"rewritemod"}manual page}.
    If you are using Ocsigen Server as a library, use the interface described
    here. Each of these functions behaves exactly as its configuration file
    counterpart. 
*)

(**
This module belongs to ocamlfind package
   [ocsigenserver.ext.rewritemod].
*)

val section : Logs.src

val run :
     ?continue:bool
  -> ?full_rewrite:bool
  -> regexp:string
  -> string
  -> unit
  -> Ocsigen.Server.instruction
(** [run ~regexp dest ()] makes it possible to use this extension without
    configuration file. Raises [Ocsigen.Extensions.Error_in_config_file] if
    [regexp] is not a valid regular expression. *)
