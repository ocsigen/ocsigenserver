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

(** Writing messages in the logs

    The log reporters that Ocsigen Server installs, and its writes to the
    access log, may be used from several domains or threads at once, and
    while the logs are reopened. Each message is formatted with no lock held,
    so a printer may log, or take a lock of the application. The formatted
    message is then written whole, in one call, to each of its destinations,
    so that messages never mix. A message logged by a printer is written
    before the message that the printer is part of. Signal handlers and
    finalisers must not log: they may run while a message is written, with
    the lock of its destination held.

    In the log files and on the terminal, a message is laid out from column
    0, then its lines after the first one are indented, newlines printed by
    [%s] included, so that a message cannot look like several ones.

    In every destination of the messages, what a terminal or a log viewer
    could act on instead of showing it is written as a backslash, an [x] and
    two hexadecimal digits per byte: the control characters other than
    newlines and tabs (ESC becomes [\x1b]), the C1 controls, the
    bidirectional formatting characters, the line and paragraph separators
    of Unicode, and the bytes that are not valid UTF-8. These escapes are
    not reversible: backslashes are kept as they are, so the four characters
    [\x1b] in a message look like an escaped ESC.

    The access log escapes the same characters in the fields that the client
    gives, between double quotes, and also escapes double quotes,
    backslashes, newlines, carriage returns and tabs with a backslash, as the
    access log of Apache does.

    Writing to a destination that fails (full disk, closed pipe...) does not
    raise: the message may be lost there, and the error is logged once, until a
    write to that destination succeeds again or the logs are reopened.

    The reporter mutex of Logs ([Logs.set_reporter_mutex]) is left to the
    application. The reporters of Ocsigen Server do not need it, and work
    with it if the application installs one. But Logs keeps that mutex
    locked while the message is formatted: a printer may then log only if
    the mutex is reentrant, and must not take a lock that another thread may
    hold while it logs. An application that installs its own reporter is
    responsible for its thread safety. *)

val access_sect : Logs.src

val accesslog : string -> unit
(** Write a message in access.log *)

val errlog : ?section:Logs.src -> string -> unit
(** Write a message in errors.log *)

val warning : ?section:Logs.src -> string -> unit
(** Write a message in warnings.log *)

val unexpected_exception : exn -> string -> unit
(** Use that function for all impossible cases in exception handlers
    ([try ... with ... | e -> unexpected_exception ...] or [Lwt.catch ...]).
    A message will be written in [warnings.log].
    Put something in the string to help locating the problem (usually the name
    of the function where is has been called).
*)

val error_log_path : unit -> string option
(** Path to the error log file, or [None] when there is no log directory. *)

val stdio_reporter : Logs.reporter
(** A reporter that writes warnings and errors to [stderr] and everything else
    to [stdout], without opening any log file. It is used by the one-command
    serve mode (where access lines are written directly to [stdout]) and to
    report command-line errors before the logging system is configured. *)

val level_of_string : string -> Logs.level option
(** [level_of_string s] is the level named [s]: ["debug"], ["info"],
    ["notice"], ["warning"], ["error"] or ["fatal"] (the same as
    ["error"]). *)

val set_source_level : string -> Logs.level option -> bool
(** [set_source_level name level] sets the level of every log source named
    [name] to [level] ([None] turns them off), and is [false] when there is
    no such source. *)

val logs_to_console : unit -> bool
(** [logs_to_console ()] is [true] when the logs go to the standard output and
    standard error rather than to log files or syslog: in the one-command
    modes, or when the configuration gives neither [<logdir>] nor [<syslog>]. *)

(**/**)

val open_files : unit -> unit
(** [open_files ()] sends the logs where the configuration says. It is
    synchronous, so that the server can open them before its Lwt loop runs. *)

val command_f : exn -> string -> string list -> unit Lwt.t

val escape_access_field : string -> string
(** [escape_access_field s] is [s] as the access log writes it between
    double quotes. *)

val syslog_reporter : Logs.reporter -> Logs.reporter
(** [syslog_reporter r] is the reporter that the syslog mode installs. It
    formats each message once, with no lock held, and sends it to the
    [Logs_syslog] reporter [r], with its control characters escaped, and to
    [stderr]. Exposed for the tests. *)
