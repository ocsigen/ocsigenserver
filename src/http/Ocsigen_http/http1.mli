(** Rules on the messages of HTTP that httpd does not enforce. *)

val valid_host : Http.Header.t -> bool
(** [valid_host headers] is [true] iff the host in the [Host] field, which
    httpd has already checked, is made of letters, digits, [-], [.] and [_]
    only, or is an IPv6 address in brackets, or is empty. This is stricter than
    RFC 3986: neither percent-encoding nor sub-delimiters (such as [,]).
    Otherwise, the server must answer 400. *)

val is_tchar : char -> bool
(** [is_tchar c] is [true] iff [c] may appear in a token, such as a field
    name (RFC 9110, section 5.6.2). *)

val is_field_value_char : char -> bool
(** [is_field_value_char c] is [true] iff [c] may appear in a field value:
    any byte but the control characters, except the horizontal tab (RFC 9110,
    section 5.5). *)
