(** Extendconfiguration: More configuration options for Ocsigen Server *)

(** If you want to use this extension with Ocsigen Server's configuration file,
    have a look at the {{!page-"extendconfiguration"}manual page}.
    If you are using Ocsigen Server as a library, use the interface described
    here. Each of these functions behaves exactly as its configuration file
    counterpart. 
*)

(**
This module belongs to ocamlfind package
   [ocsigenserver.ext.extendconfiguration].
*)

(** Example of use:
{[
let _ =
   Ocsigen.Server.start
     [ Ocsigen.Server.host ~regexp:".*"
         [ Extendconfiguration.forbidfile ~extensions:["php"] ()
         ; Staticmod.run ~dir:"static" ()
         ]
     ]
]}
 *)

val followsymlinks :
  [`Always | `No | `Owner_match] -> Ocsigen.Server.instruction

val maxuploadfilesize : int64 option -> Ocsigen.Server.instruction
(** Raises [Invalid_argument] if the size is negative. *)

val uploaddir : string option -> Ocsigen.Server.instruction
val listdirs : bool -> Ocsigen.Server.instruction

val forbidfile :
     ?files:string list
  -> ?extensions:string list
  -> ?regexps:string list
  -> unit
  -> Ocsigen.Server.instruction

val hidefile :
     ?files:string list
  -> ?extensions:string list
  -> ?regexps:string list
  -> unit
  -> Ocsigen.Server.instruction

val defaultindex : string list -> Ocsigen.Server.instruction

val contenttype :
     ?default:string
  -> ?files:(string * string) list
  -> ?extensions:(string * string) list
  -> ?regexps:(string * string) list
  -> unit
  -> Ocsigen.Server.instruction
(** The [regexps] are matched against the start of the path of the file, as in
    [<contenttype>]. Raises [Ocsigen.Extensions.Error_in_config_file] if one of
    them is not a valid regular expression. *)

val charset :
     ?default:string
  -> ?files:(string * string) list
  -> ?extensions:(string * string) list
  -> ?regexps:(string * string) list
  -> unit
  -> Ocsigen.Server.instruction
(** The [regexps] are matched against the start of the path of the file, as in
    [<charset>]. Raises [Ocsigen.Extensions.Error_in_config_file] if one of
    them is not a valid regular expression. *)
