(* A module whose initialization cannot open a file, initialized by an
   <extension name="unreadable"/> tag, and a server started with the
   configuration file given on the command line. The server is expected to
   stop at once: an alarm kills it after 30 s otherwise, so that the test
   fails instead of hanging. *)

let () =
  ignore (Unix.alarm 30);
  Ocsigen_base.Loader.set_module_init_function "unreadable" (fun () ->
      close_in (open_in "missing.txt")
  );
  Ocsigen.Server.exec_config_file ~file:Sys.argv.(1) ()
