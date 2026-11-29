Regular expressions of the configuration file, compiled with
Ocsigen_base.Lib.Netstring_pcre.whole_string_regexp.

  $ ../config-regexp/test.exe
  A top-level alternation matches only one of its branches:
  https://a\.org|https://b\.org ~ "https://a.org" -> true
  https://a\.org|https://b\.org ~ "https://b.org" -> true
  https://a\.org|https://b\.org ~ "https://a.org.evil.com" -> false
  https://a\.org|https://b\.org ~ "https://b.org.evil.com" -> false
  a|b ~ "a" -> true
  a|b ~ "b" -> true
  a|b ~ "ab" -> false
  a|b ~ "ba" -> false
  a|b ~ "xb" -> false
  
  Without alternation, the whole string must match:
  app(/.*)? ~ "app" -> true
  app(/.*)? ~ "app/x/y" -> true
  app(/.*)? ~ "apple" -> false
  app(/.*)? ~ "x/app" -> false
  
  A newline is not the end of the string:
  a.* ~ "abc" -> true
  a.* ~ "abc\nd" -> false
  40. ~ "404" -> true
  40. ~ "404\n" -> false
  
  The groups keep their numbers in substitutions:
  old/(.*)|ancient/(.*), new/\1: "old/x" -> "new/x"
  old/(.*)|ancient/(.*), new/\2: "ancient/x" -> "new/x"
  ~([^/]*)(.*), /home/\1/public_html\2: "~joe/a/b.html" -> "/home/joe/public_html/a/b.html"
  (.*)\.(html|htm), \2:\1: "dir/index.htm" -> "htm:dir/index"
  (.*), [\1]: "a/b" -> "[a/b]"
  
  An invalid regular expression is refused:
  (a|b -> Parse_error
  a) -> Parse_error
