(* Ocsigen
 * Copyright (C) 2005-2017 Vincent Balat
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

include Ocsigen_base.Config_static

exception Config_file_error of string

type ssl_info =
  { ssl_certificate : string option
  ; ssl_privatekey : string option
  ; ssl_ciphers : string option
  ; ssl_dhfile : string option
  ; ssl_curve : string option
  }

module Socket_type = struct
  type t =
    [`All | `IPv4 of Unix.inet_addr | `IPv6 of Unix.inet_addr | `Unix of string]

  let to_string = function
    | `All -> Unix.string_of_inet_addr Unix.inet_addr_any
    | `IPv4 u -> Unix.string_of_inet_addr u
    | `IPv6 u -> Unix.string_of_inet_addr u
    | `Unix s -> s
end

type socket_type = Socket_type.t

(* The sources that exist when the command line is read are those of Ocsigen
   Server and of the libraries it is linked with: only Ocsigen Server's own get
   the new level, so that, for instance, the debug messages of Cohttp stay
   hidden. The sources created afterwards, such as those of the extensions
   loaded from the configuration file, of Eliom or of the application, get it
   as their default level. *)
let set_global_log_level lvl =
  Logs.set_level ~all:false lvl;
  let open Logs.Src in
  List.iter
    (fun src ->
      if String.starts_with ~prefix:"ocsigen:" (name src) then set_level src lvl
    )
    (list ())

(* General config *)
let verbose = ref false
let silent = ref false
let log_to_stderr = ref false
let daemon = ref false
let veryverbose = ref false
let debug = ref false
let pidfile = ref (None : string option)
let command_pipe = ref (None : string option)
let logdir = ref (None : string option)
let server_name = "Ocsigen"
let full_server_name = server_name ^ "/" ^ version_number
let native_ext = if is_native then ".exe" else ".bc"
let (uploaddir : string option ref) = ref None
let syslog_facility = ref None
let minthreads = ref 10
let maxthreads = ref 30
let max_number_of_connections = ref None
let max_number_of_connections_in_effect = ref None
let default_max_number_of_connections = 10_000
let silent_client_timeout = ref 30 (* without speaking during sending frame *)
let silent_server_timeout = ref 30 (* without speaking during sending frame *)
let keepalive_timeout = ref 75
let min_data_rate = ref 500
let max_connections_per_address = ref 0
let filebuffersize = ref 8192
let maxrequestbodysize = ref (Some (Int64.of_int 8000000))
let maxrequestbodysizeinmemory = ref 1_048_576 (* 1 MiB *)
let maxuploadfilesize = ref (Some (Int64.of_int 2000000))
let maxrequestbodyparams = ref (Some 1000)
let defaultcharset = ref (Some "utf-8")
let debugmode = ref false
let disablepartialrequests = ref false
let usedefaulthostname = ref false
let respectpipeline = ref false
let maxretries = ref 10
let shutdowntimeout = ref (Some 10.)
let ssl_info = ref None
let ports = ref []
let ssl_ports = ref []
let set_uploaddir u = uploaddir := u

(* An empty path is no log directory, rather than the current directory. *)
let set_logdir s = logdir := if s = "" then None else Some s
let set_syslog_facility f = syslog_facility := f
let set_configfile s = config_file := s
let set_pidfile s = pidfile := Some s

let set_mimefile s =
  Ocsigen_http.Charset_mime.set_mime_file (if s = "" then None else Some s)

let () = set_global_log_level (Some Logs.Warning)
(* without --verbose *)

let set_verbose () =
  verbose := true;
  set_global_log_level (Some Logs.Warning)

let set_silent () = silent := true
let set_log_to_stderr b = log_to_stderr := b

let set_daemon () =
  set_silent ();
  daemon := true

let set_veryverbose () =
  verbose := true;
  veryverbose := true;
  set_global_log_level (Some Logs.Info)

let set_debug () =
  verbose := true;
  veryverbose := true;
  debug := true;
  set_global_log_level (Some Logs.Debug)

let set_minthreads i = minthreads := i
let set_maxthreads i = maxthreads := i
let set_max_number_of_connections i = max_number_of_connections := Some i
let set_client_timeout i = silent_client_timeout := i
let set_server_timeout i = silent_server_timeout := i
let set_keepalive_timeout i = keepalive_timeout := i
let set_min_data_rate i = min_data_rate := i
let set_max_connections_per_address i = max_connections_per_address := i

(* let set_keepopen_timeout i = keepopen_timeout := i *)
let set_filebuffersize i = filebuffersize := i

let checked_size name = function
  | Some size when Int64.compare size 0L < 0 ->
      invalid_arg (Printf.sprintf "%s: negative size %Ld" name size)
  | size -> size

let set_maxuploadfilesize i =
  maxuploadfilesize := checked_size "Config.set_maxuploadfilesize" i

let set_maxrequestbodysize i =
  maxrequestbodysize := checked_size "Config.set_maxrequestbodysize" i

let set_maxrequestbodysizeinmemory i = maxrequestbodysizeinmemory := i

let set_maxrequestbodyparams n =
  maxrequestbodyparams :=
    match n with
    | Some n when n < 0 ->
        invalid_arg
          (Printf.sprintf "Config.set_maxrequestbodyparams: negative number %d"
             n
          )
    | n -> n

let set_default_charset o = defaultcharset := o
let set_bindir o = bindir := o
let set_extdir o = extdir := o
let set_command_pipe s = command_pipe := Some s
let set_debugmode s = debugmode := s
let set_disablepartialrequests s = disablepartialrequests := s
let set_usedefaulthostname s = usedefaulthostname := s
let set_respect_pipeline () = respectpipeline := true
let set_maxretries i = maxretries := i
let set_shutdown_timeout s = shutdowntimeout := s
let set_ssl_info i = ssl_info := i
let set_ports l = ports := l
let set_ssl_ports l = ssl_ports := l
let get_uploaddir () = !uploaddir
let get_logdir () = !logdir
let get_syslog_facility () = !syslog_facility
let get_config_file () = !config_file
let get_pidfile () = !pidfile
let get_mimefile = Ocsigen_http.Charset_mime.mime_file
let get_verbose () = !verbose
let get_silent () = !silent
let get_log_to_stderr () = !log_to_stderr
let get_daemon () = !daemon
let get_veryverbose () = !veryverbose
let get_debug () = !debug
let get_minthreads () = !minthreads
let get_maxthreads () = !maxthreads

let get_max_number_of_connections () =
  match !max_number_of_connections_in_effect with
  | Some n -> n
  | None ->
      Option.value ~default:default_max_number_of_connections
        !max_number_of_connections

let max_number_of_connections_is_set () =
  Option.is_some !max_number_of_connections

let set_max_number_of_connections_in_effect n =
  max_number_of_connections_in_effect := Some n

let get_client_timeout () = !silent_client_timeout
let get_server_timeout () = !silent_server_timeout
let get_keepalive_timeout () = !keepalive_timeout
let get_min_data_rate () = !min_data_rate
let get_max_connections_per_address () = !max_connections_per_address
let get_filebuffersize () = !filebuffersize
let get_maxuploadfilesize () = !maxuploadfilesize
let get_maxrequestbodysize () = !maxrequestbodysize
let get_maxrequestbodysizeinmemory () = !maxrequestbodysizeinmemory
let get_maxrequestbodyparams () = !maxrequestbodyparams
let get_default_charset () = !defaultcharset
let get_bindir () = !bindir
let get_extdir () = !extdir
let get_command_pipe () = !command_pipe
let get_debugmode () = !debugmode
let get_disablepartialrequests () = !disablepartialrequests
let get_usedefaulthostname () = !usedefaulthostname
let get_respect_pipeline () = !respectpipeline
let get_maxretries () = !maxretries
let get_shutdown_timeout () = !shutdowntimeout
let get_ssl_info () = !ssl_info
let get_ports () = !ports
let get_ssl_ports () = !ssl_ports

(* The first port in [ports], skipping the Unix-domain sockets given port 0.
   The number given with a Unix-domain socket is the port of its requests,
   and 0 is none (see [Extensions.get_port]). *)
let first_port ~default ports =
  List.find_map (function `Unix _, 0 -> None | _, port -> Some port) ports
  |> Option.value ~default

let get_default_port () = first_port ~default:80 !ports
let get_default_sslport () = first_port ~default:443 !ssl_ports

let display_version () =
  print_string version_number;
  print_newline ();
  exit 0

let has_config_file = ref false
let has_configuration_file () = !has_config_file

(* The settings that the tags of [<server>] set each time the configuration
   file is read ([Parseconfig.later_pass]), as functions that put back their
   saved values. [respectpipeline] is not among them: extensions also set it
   when they are loaded, which a failed reload does not undo. *)
type settings = (unit -> unit) list

let save_settings () =
  let saved r =
    let v = !r in
    fun () -> r := v
  in
  [ saved defaultcharset
  ; saved uploaddir
  ; (let m = get_mimefile () in
     fun () -> Ocsigen_http.Charset_mime.set_mime_file m
    )
  ; saved max_number_of_connections
  ; saved maxretries
  ; saved silent_client_timeout
  ; saved silent_server_timeout
  ; saved keepalive_timeout
  ; saved min_data_rate
  ; saved max_connections_per_address
  ; saved filebuffersize
  ; saved maxrequestbodysize
  ; saved maxrequestbodysizeinmemory
  ; saved maxrequestbodyparams
  ; saved maxuploadfilesize
  ; saved command_pipe
  ; saved shutdowntimeout
  ; saved debugmode
  ; saved usedefaulthostname
  ; saved disablepartialrequests
  ; (let n = Ocsigen_base.Ocsigen_stream.get_net_buffer_size () in
     fun () -> Ocsigen_base.Ocsigen_stream.set_net_buffer_size n
    )
  ]

let restore_settings settings = List.iter (fun restore -> restore ()) settings
