(* Unit tests for [Ocsigen_base.Lib.Netstring_pcre.whole_string_regexp], with
   which the regular expressions of the configuration file are compiled. *)

open Ocsigen_base.Lib

let show_match re s =
  Printf.printf "%s ~ %S -> %b\n" re s
    (Netstring_pcre.string_match (Netstring_pcre.whole_string_regexp re) s 0
    <> None
    )

let show_replace re dest s =
  Printf.printf "%s, %s: %S -> %S\n" re dest s
    (Netstring_pcre.global_replace
       (Netstring_pcre.whole_string_regexp re)
       dest s
    )

let show_error re =
  match Netstring_pcre.whole_string_regexp re with
  | (_ : Re.re) -> Printf.printf "%s -> accepted\n" re
  | exception Re.Pcre.Parse_error -> Printf.printf "%s -> Parse_error\n" re

let () =
  print_endline "A top-level alternation matches only one of its branches:";
  List.iter
    (show_match "https://a\\.org|https://b\\.org")
    [ "https://a.org"
    ; "https://b.org"
    ; "https://a.org.evil.com"
    ; "https://b.org.evil.com"
    ];
  List.iter (show_match "a|b") ["a"; "b"; "ab"; "ba"; "xb"];
  print_newline ();
  print_endline "Without alternation, the whole string must match:";
  List.iter (show_match "app(/.*)?") ["app"; "app/x/y"; "apple"; "x/app"];
  print_newline ();
  print_endline "A newline is not the end of the string:";
  List.iter (show_match "a.*") ["abc"; "abc\nd"];
  List.iter (show_match "40.") ["404"; "404\n"];
  print_newline ();
  print_endline "The groups keep their numbers in substitutions:";
  show_replace "old/(.*)|ancient/(.*)" "new/\\1" "old/x";
  show_replace "old/(.*)|ancient/(.*)" "new/\\2" "ancient/x";
  show_replace "~([^/]*)(.*)" "/home/\\1/public_html\\2" "~joe/a/b.html";
  show_replace "(.*)\\.(html|htm)" "\\2:\\1" "dir/index.htm";
  show_replace "(.*)" "[\\1]" "a/b";
  print_newline ();
  print_endline "An invalid regular expression is refused:";
  show_error "(a|b";
  show_error "a)"
