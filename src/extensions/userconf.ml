(* Ocsigen
 * http://www.ocsigen.org
 * Module userconf.ml
 * Copyright (C) 2007 Vincent Balat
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

(* Local (users) config files *)

open Lwt.Infix

exception NoConfFile

let section = Logs.Src.create "ocsigen:ext:userconf"

let err_500 =
  Ocsigen.Extensions.Ext_stop_site
    (Ocsigen_cookie_map.empty, `Internal_server_error)

(* [request_info] is the request as it came, so that the path names the user.
   The log gives the path only: the query string may hold private data. *)
let handle_parsing_error {Ocsigen.Extensions.request_info; _} =
  let path = "/" ^ Ocsigen.Request.path_string request_info in
  function
  | Ocsigen.Extensions.Error_in_config_file s
  | Ocsigen.Config.Config_file_error s ->
      Logs.err ~src:section (fun fmt ->
          fmt "Syntax error in userconf configuration file for path %s: %s" path
            s
      );
      Lwt.return err_500
  | Ocsigen.Extensions.Error_in_user_config_file s ->
      Logs.err ~src:section (fun fmt ->
          fmt "Unauthorized option in user configuration for path %s: %s" path s
      );
      Lwt.return err_500
  | e -> Lwt.fail e

(* Answer returned by userconf when the url matches *)
let subresult new_req user_parse_site conf previous_err req req_state =
  Ocsigen.Extensions.Ext_sub_result
    (fun cookies_to_set _rs ->
      (* XXX why is rs above never used ?? *)
      Lwt.catch
        (fun () ->
          user_parse_site conf cookies_to_set
            (Ocsigen.Extensions.Req_not_found (previous_err, new_req))
          >>= fun (answer, cookies) ->
          (* The directives that follow Userconf get the request as it came,
            without the settings of the user file (request_config), the
            path that Userconf gave the request or its rewrites, whether the
            user file answered or not. Otherwise a user could, for
            instance, enable directory listings or choose the upload
            directory for the extensions of the main configuration file.
            The body and the request cache are still shared. A <rewrite>
            that restarts the request (Ext_retry_with) is left as is: the
            new request goes through all the rules again, as if the client
            had asked for it. The variants are all listed, so that a new
            one that carries a request is not forgotten here. *)
          let rec aux ((answer, cts) as r) =
            match answer with
            | Ocsigen.Extensions.Ext_sub_result sr ->
                (* XXX Are these the good cookies ?? *)
                sr cookies_to_set req_state >>= aux
            | Ocsigen.Extensions.Ext_continue_with (_, cookies, err) ->
                Lwt.return
                  (Ocsigen.Extensions.Ext_continue_with (req, cookies, err), cts)
            | Ocsigen.Extensions.Ext_found_continue_with r ->
                Lwt.return
                  ( Ocsigen.Extensions.Ext_found_continue_with
                      (fun () -> r () >|= fun (response, _) -> response, req)
                  , cts
                  )
            | Ocsigen.Extensions.Ext_found_continue_with' (r, _) ->
                Lwt.return
                  (Ocsigen.Extensions.Ext_found_continue_with' (r, req), cts)
            | Ocsigen.Extensions.(
                ( Ext_do_nothing | Ext_found _ | Ext_found_stop _ | Ext_next _
                | Ext_stop_site _ | Ext_stop_host _ | Ext_stop_all _
                | Ext_retry_with _ )) ->
                Lwt.return r
          in
          aux (answer, cookies)
        )
        (fun e ->
          handle_parsing_error req e >>= fun answer ->
          Lwt.return (answer, Ocsigen_cookie_map.empty)
        )
    )

let conf_to_xml conf =
  try [Ocsigen.Parseconfig.parse_xml_file conf]
  with Sys_error _ | Xml_light_errors.File_not_found _ -> raise NoConfFile

let gen hostpattern sitepath (regexp, conf, url, prefix, localpath) = function
  | Ocsigen.Extensions.Req_found _ ->
      (* We do not allow setting filters through userconf files right now *)
      Lwt.return Ocsigen.Extensions.Ext_do_nothing
  | Ocsigen.Extensions.Req_not_found
      (previous_err, ({Ocsigen.Extensions.request_info; request_config} as req))
    as req_state -> (
      let path = Ocsigen.Request.sub_path_string request_info in
      match Ocsigen_base.Lib.Netstring_pcre.string_match regexp path 0 with
      | None -> Lwt.return (Ocsigen.Extensions.Ext_next previous_err)
      | Some _ -> (
        try
          Logs.info ~src:section (fun fmt -> fmt "Using user configuration");
          let conf0 = Ocsigen.Extensions.replace_user_dir regexp conf path in
          let uri =
            Uri.of_string
              (Ocsigen_base.Lib.Netstring_pcre.global_replace regexp url path)
          and prefix =
            Ocsigen_base.Lib.Netstring_pcre.global_replace regexp prefix path
          and userconf_options =
            { Ocsigen.Extensions.localfiles_root =
                Ocsigen.Extensions.replace_user_dir regexp localpath path
            }
          and conf = conf_to_xml conf0 in
          let user_parse_host =
            Ocsigen.Extensions.parse_config_item (Some userconf_options)
              hostpattern request_config
          in
          (* Inside userconf, we create a new virtual site starting
           after [prefix], and use a request modified accordingly*)
          let user_parse_site =
            Ocsigen.Extensions.make_parse_config (sitepath @ [prefix])
              user_parse_host
          and new_req =
            { req with
              Ocsigen.Extensions.request_info =
                Ocsigen.Request.update ~uri request_info
            }
          in
          Lwt.return
            (subresult new_req user_parse_site conf previous_err req req_state)
        with
        | Ocsigen.Extensions.NoSuchUser | NoConfFile
        | Unix.Unix_error (Unix.EACCES, _, _)
        | Unix.Unix_error (Unix.ENOENT, _, _) ->
            Lwt.return (Ocsigen.Extensions.Ext_next previous_err)
        | e -> handle_parsing_error req e
      )
    )

let parse_config hostpattern path config_elem =
  let regexp = ref None in
  let conf = ref None in
  let url = ref None in
  let prefix = ref None in
  let localpath = ref None in
  Ocsigen.Extensions.(
    Configuration.process_element ~in_tag:"host"
      ~other_elements:(fun t _ _ -> raise (Bad_config_tag_for_extension t))
      ~elements:
        [ Configuration.element ~name:"userconf"
            ~attributes:
              [ Configuration.attribute ~name:"regexp" ~obligatory:true (fun s ->
                    let s =
                      Ocsigen_base.Lib.Netstring_pcre.regexp ("^" ^ s ^ "$")
                    in
                    regexp := Some s
                )
              ; Configuration.attribute ~name:"conf" ~obligatory:true (fun s ->
                    let s = Ocsigen.Extensions.parse_user_dir s in
                    conf := Some s
                )
              ; Configuration.attribute ~name:"url" ~obligatory:true (fun s ->
                    url := Some s
                )
              ; Configuration.attribute ~name:"prefix" ~obligatory:true
                  (fun s -> prefix := Some s
                )
              ; Configuration.attribute ~name:"localpath" ~obligatory:true
                  (fun s ->
                    let s = Ocsigen.Extensions.parse_user_dir s in
                    localpath := Some s
                )
              ]
            ()
        ]
      config_elem
  );
  let info =
    match !regexp, !conf, !url, !prefix, !localpath with
    | Some r, Some t, Some u, Some p, Some p' -> r, t, u, p, p'
    | _ -> Ocsigen.Extensions.badconfig "Missing attributes for <userconf>"
  in
  gen hostpattern path info

let () =
  Ocsigen.Extensions.register ~name:"userconf"
    ~fun_site:(fun userconf hostpattern _ path _ _ -> function
      (* A nested user file could name any [conf] and [localpath], and thus
         serve any file that the server can read. *)
      | Xml.Element ("userconf", _, _) when Option.is_some userconf ->
          raise
            (Ocsigen.Extensions.Error_in_user_config_file
               "<userconf> is not allowed in user configuration files"
            )
      | element -> parse_config hostpattern path element
    )
    ()
