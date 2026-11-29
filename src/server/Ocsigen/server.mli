(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2005
 * Vincent Balat, Denis Berthod, Nataliya Guts, Jérôme Vouillon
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

val section : Logs.src

val reload : ?file:string -> unit -> unit
(** Reload the configuration of the server. The optional parameter
    [?file] may be used to read the configuration from another
    file. *)

val exec : Xml.xml list list -> unit
(** Start the server with a configuration file. Never returns. *)

val exec_config_file : ?file:string -> unit -> unit
(** Read the configuration file [file] (by default the one set with
    {!Ocsigen.Config.set_configfile}) and start the server with it, as
    {!exec}. An error in the file is logged, and the program exits. Never
    returns. *)

val serve :
     ?address:Config.Socket_type.t
  -> ?port:int
  -> ?directory_listing:bool
  -> dir:string
  -> unit
  -> unit
(** [serve ~dir ()] starts a server that serves the static files of directory
    [dir], with no configuration file and no log directory required (logs go to
    [stdout]/[stderr]). This backs the one-command serve mode of the
    [ocsigenserver] executable ([ocsigenserver ./public]). The Staticmod
    extension is loaded dynamically on demand, so it does not need to be linked
    into the program. The server listens on [address], the loopback interface
    (127.0.0.1) by default, and on [port], 8080 by default. When
    [directory_listing] is [true], directories without an index file are
    listed. As with Staticmod in general, files and directories whose name
    starts with a dot (such as [.git] or [.env]) are neither served nor
    listed, except [/.well-known/]. There is no command pipe: the server is
    stopped with a signal. Never returns. *)

val reverse_proxy :
     ?address:Config.Socket_type.t
  -> ?port:int
  -> ?maxrequestbodysize:int64 option
  -> target:string
  -> unit
  -> unit
(** [reverse_proxy ~target ()] starts a server that forwards every request to
    the [target] base URL (for example [http://localhost:9000]), with no
    configuration file and no log directory required. This backs
    [ocsigenserver --reverse-proxy URL]. The Revproxy extension is loaded
    dynamically on demand. [address] and [port] are as for {!serve}, and
    [maxrequestbodysize] as for {!start}. There is no command pipe: the server
    is stopped with a signal. Never returns. *)

type host_config
(** A virtual host, as {!host} describes it. {!start} makes it once it has
    applied its own options, so that they apply to the host. *)

val start :
     ?ports:(Config.Socket_type.t * int) list
  -> ?ssl_ports:(Config.Socket_type.t * int) list
  -> ?ssl_info:Config.ssl_info option
  -> ?default_charset:string option
  -> ?logdir:string
  -> ?uploaddir:string option
  -> ?maxuploadfilesize:int64 option
  -> ?syslog_facility:Syslog_message.facility option
  -> ?configfile:string
  -> ?usedefaulthostname:bool
  -> ?pidfile:string
  -> ?mimefile:string
  -> ?verbose:unit
  -> ?veryverbose:unit
  -> ?silent:unit
  -> ?daemon:unit
  -> ?debug:unit
  -> ?debugmode:bool
  -> ?minthreads:int
  -> ?maxthreads:int
  -> ?max_number_of_connections:int
  -> ?client_timeout:int
  -> ?keepalive_timeout:int
  -> ?min_data_rate:int
  -> ?max_connections_per_address:int
  -> ?server_timeout:int
  -> ?shutdown_timeout:float option
  -> ?filebuffersize:int
  -> ?maxrequestbodysize:int64 option
  -> ?maxrequestbodysizeinmemory:int
  -> ?maxrequestbodyparams:int option
  -> ?bindir:string
  -> ?extdir:string
  -> ?command_pipe:string
  -> ?disablepartialrequests:bool
  -> ?respect_pipeline:unit
  -> ?maxretries:int
  -> host_config list
  -> unit
(** Start the server with some instructions. Never returns.
    It takes as main parameter a list of virtual hosts (see {!host} below). 

Options behave exactly like their {{!page-"config"}configuration file}
counterparts. Raises [Invalid_argument] if [maxuploadfilesize],
[maxrequestbodysize] or [maxrequestbodyparams] is negative. The default
charset is utf-8 unless [default_charset] gives another one, or [None] for no
charset.
*)

type instruction =
     Extensions.virtual_hosts
  -> Extensions.config_info
  -> Ocsigen_base.Lib.Url.path
  -> Extensions.extension
(** The type of instructions to be used inside an host or site.
    Instructions are defined by extensions (Staticmod, Eliom, etc.) *)

val register_static_server : (dir:string -> instruction) -> unit
(** Called by the Staticmod extension when it is loaded to publish its
    static-file serving function, so that {!serve} can use it without a static
    dependency on the extension. *)

val register_reverse_proxy_server : (target:string -> instruction) -> unit
(** Called by the Revproxy extension when it is loaded to publish its
    request-forwarding function, so that {!reverse_proxy} can use it without a
    static dependency on the extension. *)

val register_security_headers : instruction -> unit
(** Called by the Securityheaders extension when it is loaded to publish its
    instruction, so that {!serve} can add the safe-by-default security headers
    without a static dependency on the extension. *)

val register_compression : instruction -> unit
(** Called by the Deflatemod extension when it is loaded to publish a
    compression instruction with safe defaults, so that {!serve} can compress
    responses without a static dependency on the extension. *)

val host :
     ?regexp:string
  -> ?port:int
  -> ?default_hostname:string
  -> ?default_httpport:int
  -> ?default_httpsport:int
  -> ?default_protocol_is_https:bool
  -> ?mime_assoc:Ocsigen_http.Charset_mime.mime_assoc
  -> ?charset_assoc:Ocsigen_http.Charset_mime.charset_assoc
  -> ?default_directory_index:string list
  -> ?list_directory_content:bool
  -> ?follow_symlinks:[`Always | `No | `Owner_match]
  -> ?do_not_serve_404:Extensions.do_not_serve
  -> ?do_not_serve_403:Extensions.do_not_serve
  -> ?uploaddir:string option
  -> ?maxuploadfilesize:int64 option
  -> instruction list
  -> host_config
(** You can define one or several virtual hosts corresponding to a given
    server name or port. [regexp] is matched against the host name of the
    request, case-insensitively, without its final dot if any. It must match
    from the start of the name, but not up to its end: end it with [$], as in
    ["example\\.org$"], or it also matches [example.org.evil.net]. Raises
    [Invalid_argument] if [maxuploadfilesize] is negative.

    {!start} makes the host once it has applied its options, although OCaml
    evaluates [host] first. A setting not given here is then the one of the
    server: [default_charset], [uploaddir] and [maxuploadfilesize] of
    {!start}, and the first port of its [ports] and [ssl_ports] for
    [default_httpport] and [default_httpsport] (see
    {!Ocsigen.Config.get_default_port}). The instructions are applied to the
    host at that time too: an error raised by an instruction comes from
    {!start}, which stops the server with it, as for an error in a
    configuration file. {!start} makes its hosts in the order of the list, as
    the [<host>] elements of a configuration file. *)

val site :
     ?charset:string
  -> Ocsigen_base.Lib.Url.path
  -> instruction list
  -> instruction
(** Each host may contain some sub-sites corresponding to
    subdirectories in the URL.*)
