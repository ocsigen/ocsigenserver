(* Ocsigen
 * http://www.ocsigen.org
 * Module extendconfiguration.ml
 * Copyright (C) 2008 Boris Yakobowski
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

let name = "extendconfiguration"
let bad_config s = raise (Ocsigen.Extensions.Error_in_config_file s)

let gen configfun = function
  | Ocsigen.Extensions.Req_found _ ->
      Lwt.return Ocsigen.Extensions.Ext_do_nothing
  | Ocsigen.Extensions.Req_not_found
      (err, ({Ocsigen.Extensions.request_config; _} as request)) ->
      Logs.info (fun fmt -> fmt "Updating configuration");
      let request =
        { request with
          Ocsigen.Extensions.request_config = configfun request_config
        }
      in
      Lwt.return
        (Ocsigen.Extensions.Ext_continue_with
           (request, Ocsigen_cookie_map.empty, err)
        )

(* The <regexp> of <charset> and <contenttype> is matched against the start of
   the path of the file, not the whole path. *)
let file_regexp tag regexp =
  Ocsigen.Extensions.config_regexp ~whole:false
    ~where:(Printf.sprintf "<regexp> of <%s>" tag)
    regexp

let apply_all updates assoc =
  List.fold_left (fun assoc update -> update assoc) assoc updates

let gather_do_not_serve_files tag =
  let rec aux (regexps, files, extensions) = function
    | [] ->
        { Ocsigen.Extensions.do_not_serve_regexps = regexps
        ; do_not_serve_files = files
        ; do_not_serve_extensions = extensions
        }
    | Xml.Element ("regexp", [("regexp", f)], []) :: q ->
        aux (f :: regexps, files, extensions) q
    | Xml.Element ("file", [("file", f)], []) :: q ->
        aux (regexps, f :: files, extensions) q
    | Xml.Element ("extension", [("ext", f)], []) :: q ->
        aux (regexps, files, f :: extensions) q
    | _ :: _ -> bad_config ("invalid options in tag " ^ tag)
  in
  aux ([], [], [])

exception Bad_regexp of string

let check_regexp_list =
  let hashtbl = Hashtbl.create 17 in
  List.iter @@ fun r ->
  try Hashtbl.find hashtbl r
  with Not_found -> (
    try
      ignore (Ocsigen_base.Lib.Netstring_pcre.regexp r : Re.re);
      Hashtbl.add hashtbl r ()
    with _ -> raise (Bad_regexp r)
  )

let fun_site usermode _ _ _ _ _ = function
  | Xml.Element ("listdirs", [("value", "true")], []) ->
      gen @@ fun config ->
      {config with Ocsigen.Extensions.list_directory_content = true}
  | Xml.Element ("listdirs", [("value", "false")], []) ->
      gen @@ fun config ->
      {config with Ocsigen.Extensions.list_directory_content = false}
  | Xml.Element (("listdirs" as s), _, _) ->
      Ocsigen.Extensions.badconfig "Bad syntax for tag %s" s
  | Xml.Element ("followsymlinks", [("value", follow_symlinks)], []) ->
      let follow_symlinks =
        match follow_symlinks with
        | "never" -> `No
        | "always" -> (
          match usermode with
          | None -> `Always
          | Some _ ->
              raise
                (Ocsigen.Extensions.Error_in_user_config_file
                   "Cannot specify value 'always' for option 'followsymlinks' \
                    in userconf files"
                )
        )
        | "ownermatch" -> `Owner_match
        | _ ->
            bad_config
              ("Wrong value \"" ^ follow_symlinks
             ^ "\" for option \"followsymlinks\""
              )
      in
      gen @@ fun config -> {config with Ocsigen.Extensions.follow_symlinks}
  | Xml.Element (("followsymlinks" as s), _, _) ->
      Ocsigen.Extensions.badconfig "Bad syntax for tag %s" s
  | Xml.Element ("charset", attrs, exts) ->
      let update = function
        | Xml.Element ("extension", [("ext", extension); ("value", charset)], [])
          ->
            fun charset_assoc ->
              Ocsigen_http.Charset_mime.update_charset_ext charset_assoc
                extension charset
        | Xml.Element ("file", [("file", file); ("value", charset)], []) ->
            fun charset_assoc ->
              Ocsigen_http.Charset_mime.update_charset_file charset_assoc file
                charset
        | Xml.Element ("regexp", [("regexp", regexp); ("value", charset)], [])
          ->
            let r = file_regexp "charset" regexp in
            fun charset_assoc ->
              Ocsigen_http.Charset_mime.update_charset_regexp charset_assoc r
                charset
        | _ -> bad_config "invalid subtag in option charset"
      in
      let updates = List.map update exts in
      gen (fun config ->
          let config =
            match attrs with
            | [("default", s)] ->
                { config with
                  Ocsigen.Extensions.charset_assoc =
                    Ocsigen_http.Charset_mime.set_default_charset
                      config.Ocsigen.Extensions.charset_assoc s
                }
            | [] -> config
            | _ ->
                bad_config
                  "Only attribute \"default\" is permitted for option \
                   \"charset\""
          in
          { config with
            Ocsigen.Extensions.charset_assoc =
              apply_all updates config.Ocsigen.Extensions.charset_assoc
          }
      )
  | Xml.Element ("contenttype", attrs, exts) ->
      let update = function
        | Xml.Element ("extension", [("ext", extension); ("value", mime)], [])
          ->
            fun mime_assoc ->
              Ocsigen_http.Charset_mime.update_mime_ext mime_assoc extension
                mime
        | Xml.Element ("file", [("file", file); ("value", mime)], []) ->
            fun mime_assoc ->
              Ocsigen_http.Charset_mime.update_mime_file mime_assoc file mime
        | Xml.Element ("regexp", [("regexp", regexp); ("value", mime)], []) ->
            let r = file_regexp "contenttype" regexp in
            fun mime_assoc ->
              Ocsigen_http.Charset_mime.update_mime_regexp mime_assoc r mime
        | _ -> bad_config "invalid subtag in option mime"
      in
      let updates = List.map update exts in
      gen (fun config ->
          let config =
            match attrs with
            | [("default", s)] ->
                { config with
                  Ocsigen.Extensions.mime_assoc =
                    Ocsigen_http.Charset_mime.set_default_mime
                      config.Ocsigen.Extensions.mime_assoc s
                }
            | [] -> config
            | _ ->
                bad_config
                  "Only attribute \"default\" is permitted for option \
                   \"contenttype\""
          in
          { config with
            Ocsigen.Extensions.mime_assoc =
              apply_all updates config.Ocsigen.Extensions.mime_assoc
          }
      )
  | Xml.Element ("defaultindex", [], l) ->
      let rec aux indexes = function
        | [] -> List.rev indexes
        | Xml.Element ("index", [], [Xml.PCData f]) :: q -> aux (f :: indexes) q
        | _ :: _ ->
            bad_config
              "subtags must be of the form <index>...</index> in option \
               defaultindex"
      in
      gen (fun config ->
          {config with Ocsigen.Extensions.default_directory_index = aux [] l}
      )
  | Xml.Element (("defaultindex" as s), _, _) ->
      Ocsigen.Extensions.badconfig "Bad syntax for tag %s" s
  | Xml.Element ("hidefile", [], l) -> (
      let do_not_serve = gather_do_not_serve_files "hidefile" l in
      try
        check_regexp_list do_not_serve.Ocsigen.Extensions.do_not_serve_regexps;
        gen (fun config ->
            { config with
              Ocsigen.Extensions.do_not_serve_404 =
                Ocsigen.Extensions.join_do_not_serve do_not_serve
                  config.Ocsigen.Extensions.do_not_serve_404
            }
        )
      with Bad_regexp r ->
        Ocsigen.Extensions.badconfig "Invalid regexp %s in %s" r "hidefile"
    )
  | Xml.Element (("hidefile" as s), _, _) ->
      Ocsigen.Extensions.badconfig "Bad syntax for tag %s" s
  | Xml.Element ("forbidfile", [], l) -> (
      let do_not_serve = gather_do_not_serve_files "forbidfile" l in
      try
        check_regexp_list do_not_serve.Ocsigen.Extensions.do_not_serve_regexps;
        gen (fun config ->
            { config with
              Ocsigen.Extensions.do_not_serve_403 =
                Ocsigen.Extensions.join_do_not_serve do_not_serve
                  config.Ocsigen.Extensions.do_not_serve_403
            }
        )
      with Bad_regexp r ->
        Ocsigen.Extensions.badconfig "Invalid regexp %s in %s" r "forbidfile"
    )
  | Xml.Element (("forbidfile" as s), _, _) ->
      Ocsigen.Extensions.badconfig "Bad syntax for tag %s" s
  (* An empty element, which Xml-light reads with no content, forbids
     uploads. *)
  | Xml.Element ("uploaddir", [], ([] | [Xml.PCData ""])) ->
      gen (fun config -> {config with Ocsigen.Extensions.uploaddir = None})
  | Xml.Element ("uploaddir", [], [Xml.PCData s]) ->
      gen (fun config -> {config with Ocsigen.Extensions.uploaddir = Some s})
  | Xml.Element (("uploaddir" as s), _, _) ->
      Ocsigen.Extensions.badconfig "Bad syntax for tag %s" s
  | Xml.Element (("maxuploadfilesize" as tag), [], [Xml.PCData s]) ->
      let s =
        try Ocsigen.Parseconfig.parse_size_tag "maxuploadfilesize" s
        with Ocsigen.Config.Config_file_error _ ->
          Ocsigen.Extensions.badconfig "Bad syntax for tag %s" tag
      in
      gen @@ fun config -> {config with Ocsigen.Extensions.maxuploadfilesize = s}
  | Xml.Element (("maxuploadfilesize" as s), _, _) ->
      Ocsigen.Extensions.badconfig "Bad syntax for tag %s" s
  | Xml.Element (t, _, _) ->
      raise (Ocsigen.Extensions.Bad_config_tag_for_extension t)
  | _ ->
      raise
        (Ocsigen.Extensions.Error_in_config_file
           "Unexpected data in config file"
        )

let () = Ocsigen.Extensions.register ~name ~fun_site ()

let maxuploadfilesize s =
  let s =
    Ocsigen.Config.checked_size "Extendconfiguration.maxuploadfilesize" s
  in
  fun _ _ _ ->
    gen @@ fun config -> {config with Ocsigen.Extensions.maxuploadfilesize = s}

let uploaddir d _ _ _ =
  gen @@ fun config -> {config with Ocsigen.Extensions.uploaddir = d}

let followsymlinks v _ _ _ =
  gen @@ fun config -> {config with Ocsigen.Extensions.follow_symlinks = v}

let listdirs v _ _ _ =
  gen @@ fun config ->
  {config with Ocsigen.Extensions.list_directory_content = v}

let forbidfile ?(files = []) ?(extensions = []) ?(regexps = []) () _ _ _ =
  let do_not_serve =
    { Ocsigen.Extensions.do_not_serve_regexps = regexps
    ; do_not_serve_files = files
    ; do_not_serve_extensions = extensions
    }
  in
  check_regexp_list do_not_serve.Ocsigen.Extensions.do_not_serve_regexps;
  gen @@ fun config ->
  { config with
    Ocsigen.Extensions.do_not_serve_403 =
      Ocsigen.Extensions.join_do_not_serve do_not_serve
        config.Ocsigen.Extensions.do_not_serve_403
  }

let hidefile ?(files = []) ?(extensions = []) ?(regexps = []) () _ _ _ =
  let do_not_serve =
    { Ocsigen.Extensions.do_not_serve_regexps = regexps
    ; do_not_serve_files = files
    ; do_not_serve_extensions = extensions
    }
  in
  check_regexp_list do_not_serve.Ocsigen.Extensions.do_not_serve_regexps;
  gen @@ fun config ->
  { config with
    Ocsigen.Extensions.do_not_serve_404 =
      Ocsigen.Extensions.join_do_not_serve do_not_serve
        config.Ocsigen.Extensions.do_not_serve_404
  }

let defaultindex v _ _ _ =
  gen @@ fun config ->
  {config with Ocsigen.Extensions.default_directory_index = v}

let contenttype ?default ?(files = []) ?(extensions = []) ?(regexps = []) () =
  let regexps =
    List.map
      (fun (regexp, mime) -> file_regexp "contenttype" regexp, mime)
      regexps
  in
  fun _ _ _ ->
    gen @@ fun config ->
    let mime_assoc = config.Ocsigen.Extensions.mime_assoc in
    let mime_assoc =
      match default with
      | None -> mime_assoc
      | Some s -> Ocsigen_http.Charset_mime.set_default_mime mime_assoc s
    in
    let mime_assoc =
      List.fold_left
        (fun ma (file, mime) ->
          Ocsigen_http.Charset_mime.update_mime_file ma file mime
        )
        mime_assoc files
    in
    let mime_assoc =
      List.fold_left
        (fun ma (ext, mime) ->
          Ocsigen_http.Charset_mime.update_mime_ext ma ext mime
        )
        mime_assoc extensions
    in
    let mime_assoc =
      List.fold_left
        (fun ma (regexp, mime) ->
          Ocsigen_http.Charset_mime.update_mime_regexp ma regexp mime
        )
        mime_assoc regexps
    in
    {config with Ocsigen.Extensions.mime_assoc}

let charset ?default ?(files = []) ?(extensions = []) ?(regexps = []) () =
  let regexps =
    List.map
      (fun (regexp, charset) -> file_regexp "charset" regexp, charset)
      regexps
  in
  fun _ _ _ ->
    gen @@ fun config ->
    let charset_assoc = config.Ocsigen.Extensions.charset_assoc in
    let charset_assoc =
      match default with
      | None -> charset_assoc
      | Some s -> Ocsigen_http.Charset_mime.set_default_charset charset_assoc s
    in
    let charset_assoc =
      List.fold_left
        (fun ma (file, charset) ->
          Ocsigen_http.Charset_mime.update_charset_file ma file charset
        )
        charset_assoc files
    in
    let charset_assoc =
      List.fold_left
        (fun ma (ext, charset) ->
          Ocsigen_http.Charset_mime.update_charset_ext ma ext charset
        )
        charset_assoc extensions
    in
    let charset_assoc =
      List.fold_left
        (fun ma (regexp, charset) ->
          Ocsigen_http.Charset_mime.update_charset_regexp ma regexp charset
        )
        charset_assoc regexps
    in
    {config with Ocsigen.Extensions.charset_assoc}
