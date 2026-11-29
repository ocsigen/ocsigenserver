(* A message cannot write a line that looks like another message: the
   reporter of the log files indents the lines of a message after the first
   one. A user file of Userconf, for instance, could give a value with a
   newline, which an error message quotes. *)

let src = Logs.Src.create "test:reporter-lines"

(* [check dir log expected] checks that errors.log in [dir] holds only the
   message logged by [log], and that this message is [expected column],
   [column] being where the message starts on its first line. *)
let check dir log expected =
  log ();
  let printed = Log_test.read dir "errors.log" in
  let header = ": test:reporter-lines: [ERROR] " in
  let rec find i =
    if i + String.length header > String.length printed
    then Log_test.fail "no log line in errors.log: %S" printed
    else if String.sub printed i (String.length header) = header
    then i + String.length header
    else find (i + 1)
  in
  let column = find 0 in
  if String.contains (String.sub printed 0 column) '\n'
  then Log_test.fail "more than one message in errors.log: %S" printed;
  let message = String.sub printed column (String.length printed - column) in
  if message <> expected column
  then Log_test.fail "errors.log: %S instead of %S" message (expected column);
  (* The next message is checked alone. *)
  Out_channel.with_open_text (Filename.concat dir "errors.log") ignore

let () =
  let dir = Log_test.open_log_dir () in
  (* A newline printed by [%s] is followed by the indentation, so the next
     line cannot pass for another message. *)
  check dir
    (fun () ->
      Logs.err ~src (fun m -> m "Wrong value %s" "x\nocsigen:main: [ERROR] FAKE")
    )
    (fun column ->
      "Wrong value x\n" ^ String.make column ' '
      ^ "ocsigen:main: [ERROR] FAKE\n"
    );
  (* Empty lines stay empty, with no trailing spaces. *)
  check dir
    (fun () -> Logs.err ~src (fun m -> m "%s" "first line\n\nthird line\n"))
    (fun column -> "first line\n\n" ^ String.make column ' ' ^ "third line\n\n");
  (* Break hints still give indented lines, as before. *)
  check dir
    (fun () -> Logs.err ~src (fun m -> m "first line@\nsecond line\t(tab kept)"))
    (fun column ->
      "first line\n" ^ String.make column ' ' ^ "second line\t(tab kept)\n"
    );
  Log_test.remove_log_dir dir
