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

(** This module contains some auxiliaries for the Ocsigenserver. In contrast to
    {!Ocsigen_lib_base}, the function may also refer to libraries other than the
    standard library.
*)

include
  module type of Ocsigen_lib_base
    with type poly = Ocsigen_lib_base.poly
     and type yesnomaybe = Ocsigen_lib_base.yesnomaybe
     and type 'a Clist.t = 'a Ocsigen_lib_base.Clist.t
     and type 'a Clist.node = 'a Ocsigen_lib_base.Clist.node

val make_cryptographic_safe_string : unit -> string
(** Generate an unique and cryptographically safe random string.
    It is impossible to guess for other people and
    will never return twice the same value (with very good probabilities). *)

val with_lock : Mutex.t -> (unit -> 'a) -> 'a
(** [with_lock m f] is [f ()], with [m] locked. [m] is unlocked when [f]
    returns or raises. This is [Mutex.protect], which OCaml 4.14 does not
    have. *)

module String : module type of String_base

module Ip_address : sig
  exception No_such_host

  val get_inet_addr : ?v6:bool -> string -> Unix.inet_addr Lwt.t
end

module Filename : sig
  include module type of Filename

  (* val basename : string -> string *)
  (* val extension : string -> string *)
  val extension_no_directory : string -> string
end

module Url : sig
  include module type of Url_base with type t = Url_base.t

  val fixup_url_string : t -> t
  val encode : ?plus:bool -> string -> string
  val decode : ?plus:bool -> string -> string
  val make_encoded_parameters : (string * string) list -> string
  val string_of_url_path : encode:bool -> path -> uri

  val split_decoded_path : string -> path
  (** [split_decoded_path s] splits the path [s] on its slashes and
      percent-decodes each of the resulting segments.

      A segment that decodes to something containing a slash is split
      again: a path is a list of segments and cannot represent a slash
      inside one, so an encoded slash is a separator like any other.
      [remove_dotdot] is then applied, so that neither a literal nor an
      encoded ".." can be used to walk up the tree. *)

  val parse :
       t
    -> bool option
       * string option
       * int option
       * string
       * string list
       * string option
       * (string * string) list Lazy.t
  (** [parse url] returns a tuple containing information about [url]
      {ul
      {- If url contains scheme 'https'}
      {- host of url (ex: http://www.ocsigen.org/ -> www.ocsigen.org)}
      {- port of url}
      {- path as [string] without first '/'}
      {- path as [string list]}
      {- GET query of url}
      {- lazy value to decode GET query }
      }
  *)

  val prefix_and_path_of_t : string -> string * string list
  (** [prefix_and_path_of_t url] splits [url] in a couple [(prefix, path)] where
      [prefix] is ["http(s)://host:port"] and [path] is the path as [string list]

      Example: [prefix_and_path_of_t "http://ocsigen.org:80/tuto/manual"]
      returns [("http://ocsigen.org:80", ["tuto", "manual"])].
   *)
end

(**/**)

(* This exists to facilitate transition away from Ocamlnet. Do not use
   for new code! *)
module Netstring_pcre : sig
  open Re

  val regexp : string -> Pcre.regexp

  val whole_string_regexp : string -> Pcre.regexp
  (** [whole_string_regexp s] is [regexp s], but it matches only a whole
      string, from its start to its end: the regular expressions of the
      configuration file are compiled with it. A top-level alternation is
      safe: ["a|b"] matches ["a"] and ["b"] only, not every string that starts
      with [a] or ends with [b] as ["^a|b$"] would. The end is that of the
      string, not of a line: ["a"] does not match ["a\n"]. The groups of [s]
      keep their numbers, for the substitutions of {!global_replace}.
      @raise Re.Pcre.Parse_error
        if [s] is not a valid regular expression.
      @raise Re.Pcre.Not_supported
        if [s] uses a construct that [Re] does not support. *)

  val matched_group : Pcre.groups -> int -> string -> string
  val matched_string : Pcre.groups -> string -> string
  val global_replace : Pcre.regexp -> string -> string -> string
  val search_forward : Pcre.regexp -> string -> int -> int * Pcre.groups
  val split : Pcre.regexp -> string -> string list
  val string_match : Pcre.regexp -> string -> int -> Pcre.groups option
end

module Date : sig
  val localtime : float -> Unix.tm
  (** [localtime t] is [Unix.localtime t]. [Unix.localtime] and [Unix.gmtime]
      may return a buffer shared by the whole program, and with OCaml 5,
      several domains may call them at once. Ocsigen Server calls them
      through {!localtime} and {!gmtime}, one at a time, so these may be used
      from several domains or threads at once. Other direct calls are not
      protected. *)

  val gmtime : float -> Unix.tm
  (** [gmtime t] is [Unix.gmtime t], as {!localtime} for its use from several
      domains or threads. *)

  val to_string : float -> string
  (** Converts Unix GMT date to string *)

  val name_of_month : int -> string
  (** Three-letter English abbreviation of a month, [0] for January to [11] for
      December (as in {!Unix.tm.tm_mon}).
      @raise Failure if the argument is out of range. *)
end
