(* Parse the configuration file given on the command line as the server
   does, and say whether <server> has a <logdir> child. The other children
   depend on the options given to ./configure. *)

let () =
  match Xml.parse_file Sys.argv.(1) with
  | Xml.Element ("ocsigen", _, [Xml.Element ("server", _, children)]) ->
      let is_logdir = function
        | Xml.Element ("logdir", _, _) -> true
        | Xml.Element _ | Xml.PCData _ -> false
      in
      print_endline
        ( if List.exists is_logdir children
          then "<logdir> set"
          else "no <logdir>"
        )
  | _ ->
      prerr_endline "Not a single <server> inside <ocsigen>";
      exit 1
  | exception Xml.Error e ->
      prerr_endline (Xml.error e);
      exit 1
