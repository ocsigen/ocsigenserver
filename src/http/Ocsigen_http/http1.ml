(* The characters of DNS names. RFC 3986 also allows sub-delimiters, such as
   "," or ";", and percent-encoded octets in a registered name. They are
   refused: a proxy in front of the server may read such a name differently
   (as a list, or decoded, as the server matches virtual hosts against the
   decoded name), and choose another virtual host than the server does. *)
let is_reg_name_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' -> true
  | _ -> false

let valid_host headers =
  Http.Header.get_multi headers "host"
  |> List.for_all
       (String.for_all (function
         | ':' | '[' | ']' -> true
         | c -> is_reg_name_char c
       ))

(* Field values are made of visible characters, spaces, horizontal tabs and
   non-ASCII bytes (RFC 9110, section 5.5): no other control character. *)
let is_field_value_char = function
  | '\t' -> true
  | '\000' .. '\031' | '\127' -> false
  | _ -> true

(* tchar (RFC 9110, section 5.6.2). *)
let is_tchar = function
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`'
  | '|' | '~' ->
      true
  | _ -> false
