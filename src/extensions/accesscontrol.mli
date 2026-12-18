(* Ocsigen
 * http://www.ocsigen.org
 * Module accesscontrol.ml
 * Copyright (C) 2007 Vincent Balat, Stéphane Glondu
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

(** Accesscontrol: Conditional access to some sites *)

(** If you want to use this extension with Ocsigen Server's configuration file, 
    have a look at the {{!page-"accesscontrol"}manual page}.
    If you are using Ocsigen Server as a library, use the interface described
    here. Each of these functions behaves exactly as its configuration file
    counterpart. 
*)

(**
This module belongs to ocamlfind package
   [ocsigenserver.ext.accesscontrol].
*)

(** Example of use (with {{!page-"redirectmod"}Redirectmod}):
{[
let _ =
  Ocsigen.Server.start
    [ Ocsigen.Server.host ~regexp:".*"
        [ Accesscontrol.(
            if_ (not_ ssl)
              [ Redirectmod.run
                  ~redirection:
                    (Redirectmod.create_redirection ~full_url:false
                       ~regexp:"(.* )" "https://yourdomain.org/\\1")
                  () ]
              [ ... ]) ]
    ]
]}
 *)

type condition

val ip : string -> condition
val port : int -> condition
val ssl : condition

val header : name:string -> regexp:string -> condition
(** [header ~name ~regexp] is true when a value of header [name] matches
    [regexp] as a whole. Raises [Ocsigen.Extensions.Error_in_config_file] if
    [regexp] is not a valid regular expression. *)

val method_ : Cohttp.Code.meth -> condition
val protocol : Cohttp.Code.version -> condition

val path : regexp:string -> condition
(** [path ~regexp] is true when the path of the request, relative to the
    site, matches [regexp] as a whole. Raises
    [Ocsigen.Extensions.Error_in_config_file] if [regexp] is not a valid
    regular expression. *)

val and_ : condition list -> condition
val or_ : condition list -> condition
val not_ : condition -> condition

val if_ :
     condition
  -> Ocsigen.Server.instruction list
  -> Ocsigen.Server.instruction list
  -> Ocsigen.Server.instruction

val iffound : Ocsigen.Server.instruction list -> Ocsigen.Server.instruction

val ifnotfound :
  ?code:string -> Ocsigen.Server.instruction list -> Ocsigen.Server.instruction
(** [ifnotfound ?code instrs] runs [instrs] if no page has been found so far,
    and, with [code], if the error code matches it as a whole. Raises
    [Ocsigen.Extensions.Error_in_config_file] if [code] is not a valid regular
    expression. *)

val notfound : Ocsigen.Server.instruction
val nextsite : Ocsigen.Server.instruction
val nexthost : Ocsigen.Server.instruction
val stop : Ocsigen.Server.instruction
val forbidden : Ocsigen.Server.instruction

val allow_forward_for :
  ?proxies:string list -> unit -> Ocsigen.Server.instruction
(** [allow_forward_for ~proxies ()] takes the address of the client from
    X-Forwarded-For: the rightmost one that is not in [proxies], a list of
    addresses or networks such as ["10.0.0.0/8"] (none by default), or the
    leftmost one if all are in [proxies]. It raises
    [Ocsigen.Extensions.Error_in_config_file] if an element of [proxies] is
    neither an address nor a network. *)

val allow_forward_proto : unit -> Ocsigen.Server.instruction
val section : Logs.src
