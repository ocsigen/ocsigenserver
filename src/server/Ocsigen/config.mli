(* Ocsigen
 * Copyright (C) 2005 Vincent Balat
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

(** Configuring Ocsigen server *)

open Ocsigen_base.Lib

type ssl_info =
  { ssl_certificate : string option
  ; ssl_privatekey : string option
  ; ssl_ciphers : string option
  ; ssl_dhfile : string option
  ; ssl_curve : string option
  }

module Socket_type : sig
  type t =
    [`All | `IPv4 of Unix.inet_addr | `IPv6 of Unix.inet_addr | `Unix of string]

  val to_string : t -> string
end

type socket_type = Socket_type.t

exception Config_file_error of string

val set_global_log_level : Logs.level option -> unit
(** [set_global_log_level l] sets the level of the existing Ocsigen Server log
    sources (named [ocsigen:...]) to [l], and makes [l] the default level of
    the sources created afterwards. The other existing sources keep their
    level: unlike [Logs.set_level], this does not turn on the excessive
    logging of Cohttp. *)

val server_name : string
val full_server_name : string
val version_number : string
val is_native : bool
val native_ext : string
val builtin_packages : String.Set.t

val set_logdir : string -> unit
(** The directory of the log files. Without it, or with an empty path, there is
    no log directory: unless syslog is used, the logs go to [stdout] and
    [stderr]. The server refuses to start with both a log directory and a
    syslog facility. *)

val set_syslog_facility : Syslog_message.facility option -> unit
(** The syslog facility the logs go to, instead of log files. [None] means no
    syslog. The server refuses to start with both a facility and a log
    directory. *)

val set_configfile : string -> unit
val set_pidfile : string -> unit

val set_mimefile : string -> unit
(** The mime.types file whose types come after the [<contenttype>] rules (see
    {!Ocsigen_http.Charset_mime.find_mime}). An empty path means none. *)

val set_verbose : unit -> unit
val set_silent : unit -> unit

val set_log_to_stderr : bool -> unit
(** When set to [true], logs are written to [stdout]/[stderr] instead of the log
    files under {!get_logdir}. Used by the one-command serve mode so that no log
    directory needs to exist. *)

val set_daemon : unit -> unit
val set_veryverbose : unit -> unit
val set_debug : unit -> unit
val set_minthreads : int -> unit
val set_maxthreads : int -> unit
val set_max_number_of_connections : int -> unit
val set_client_timeout : int -> unit
val set_server_timeout : int -> unit

val set_keepalive_timeout : int -> unit
(** Seconds a kept-alive connection may stay idle between two requests; 0 for
    no bound. See [<keepalivetimeout>] in the configuration file. *)

val set_min_data_rate : int -> unit
(** Bytes per second: the minimum rate of a request body, and of a response the
    client reads, past a grace of one client timeout; 0 for no minimum. See
    [<mindatarate>] in the configuration file. *)

val set_max_connections_per_address : int -> unit
(** The maximum number of simultaneous connections from a single client
    address; 0 for no limit. See [<maxconnectionsperaddress>] in the
    configuration file. *)

(* val set_keepopen_timeout : int -> unit *)
val set_filebuffersize : int -> unit

val set_maxrequestbodysize : int64 option -> unit
(** Raises [Invalid_argument] if the size is negative. *)

val set_maxrequestbodysizeinmemory : int -> unit

val set_maxrequestbodyparams : int option -> unit
(** [set_maxrequestbodyparams n] sets the maximum number of parameters of a
    request body, fields and files together; [None] for no limit. See
    [<maxrequestbodyparams>] in the configuration file. Raises
    [Invalid_argument] if [n] is negative. *)

val set_default_charset : string option -> unit
(** [set_default_charset c] sets the charset of the hosts that give none
    themselves. [None] is no charset: the text responses then have none. *)

val set_bindir : string -> unit
val set_extdir : string -> unit

val set_command_pipe : string -> unit
(** The path of the command pipe. Without it, the server has no command pipe. *)

val set_debugmode : bool -> unit
val set_disablepartialrequests : bool -> unit
val set_usedefaulthostname : bool -> unit
val set_respect_pipeline : unit -> unit
val set_maxretries : int -> unit
val set_shutdown_timeout : float option -> unit
val set_ssl_info : ssl_info option -> unit
val set_ports : (socket_type * int) list -> unit
val set_ssl_ports : (socket_type * int) list -> unit

val get_logdir : unit -> string option
(** The directory of the log files, or [None] if there is none. *)

val get_syslog_facility : unit -> Syslog_message.facility option
val get_config_file : unit -> string
val get_pidfile : unit -> string option

val get_mimefile : unit -> string option
(** The mime.types file, or [None] if there is none (the default). *)

val get_verbose : unit -> bool
val get_silent : unit -> bool
val get_log_to_stderr : unit -> bool
val get_daemon : unit -> bool
val get_veryverbose : unit -> bool
val get_debug : unit -> bool
val get_minthreads : unit -> int
val get_maxthreads : unit -> int

val get_max_number_of_connections : unit -> int
(** The maximum number of simultaneous connections: the value set, or
    {!default_max_number_of_connections}. Once the server has started, it is
    the value in effect, which the server lowers if the limit on open files
    does not allow as many connections (see {!Open_files}). *)

val default_max_number_of_connections : int
(** 10 000. *)

val max_number_of_connections_is_set : unit -> bool
(** Whether the maximum number of simultaneous connections was set, rather
    than left to its default. *)

val set_max_number_of_connections_in_effect : int -> unit
(** [set_max_number_of_connections_in_effect n] records [n] as the value in
    effect, which {!get_max_number_of_connections} is from then on. The server
    calls it at startup, once it has fitted the value to the limit on open
    files. *)

val get_client_timeout : unit -> int
val get_server_timeout : unit -> int

val has_configuration_file : unit -> bool
(** returns true if Ocsigen Server is running with a configuration file, *)

val get_keepalive_timeout : unit -> int
val get_min_data_rate : unit -> int
val get_max_connections_per_address : unit -> int

(*val get_keepopen_timeout : unit -> int*)
val get_filebuffersize : unit -> int
val get_maxrequestbodysize : unit -> int64 option
val get_maxrequestbodysizeinmemory : unit -> int

val get_maxrequestbodyparams : unit -> int option
(** The maximum number of parameters of a request body, [Some 1000] unless
    {!set_maxrequestbodyparams} changed it. *)

val get_default_charset : unit -> string option
(** [get_default_charset ()] is the charset of the hosts that give none
    themselves, [Some "utf-8"] unless {!set_default_charset} changed it. *)

val get_bindir : unit -> string
val get_extdir : unit -> string

val get_command_pipe : unit -> string option
(** The path of the command pipe, or [None] if the server has none. *)

val get_debugmode : unit -> bool
val get_disablepartialrequests : unit -> bool
val get_usedefaulthostname : unit -> bool
val get_respect_pipeline : unit -> bool

val get_default_port : unit -> int
(** [get_default_port ()] is the first port of {!get_ports}, or 80 if there is
    none. A Unix-domain socket given port 0 has none and is skipped; the
    number given with another one is the port of its requests. *)

val get_default_sslport : unit -> int
(** [get_default_sslport ()] is as {!get_default_port} for {!get_ssl_ports},
    or 443. *)

val get_maxretries : unit -> int
val get_shutdown_timeout : unit -> float option
val get_ssl_info : unit -> ssl_info option
val get_ports : unit -> (socket_type * int) list
val get_ssl_ports : unit -> (socket_type * int) list
val display_version : unit -> 'a

(**/**)

(* Global setting for upload directory. This can be overwritten
   on a per-site basis. Thus, use only the value inside the [ri.request_config]
   field of a request (which can be changed by the extension
   [Extendconfiguration]) *)
val set_uploaddir : string option -> unit
val get_uploaddir : unit -> string option

(* Same thing for upload size *)
val set_maxuploadfilesize : int64 option -> unit
(** Raises [Invalid_argument] if the size is negative. *)

val get_maxuploadfilesize : unit -> int64 option
val has_config_file : bool ref

val checked_size : string -> int64 option -> int64 option
(** [checked_size name size] is [size], a size limit given to [name].
    Raises [Invalid_argument] if it is negative. *)

type settings
(** The settings that the tags of [<server>] set each time the configuration
    file is read, such as [<maxretries>] or [<usedefaulthostname/>], unlike
    those read at start-up only, such as the ports. *)

val save_settings : unit -> settings
(** [save_settings ()] is the current value of the settings. *)

val restore_settings : settings -> unit
(** [restore_settings s] sets the settings back to their values in [s]. *)
