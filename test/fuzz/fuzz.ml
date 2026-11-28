(* Property tests of the parsers of HTTP messages, with Crowbar: dune test
   runs them on a fixed set of inputs, and they can be run on others, or with
   AFL for a long search (see README.md). *)

open Crowbar

(* {1 Generators} *)

let pp_char ppf c = pp ppf "%C" c

(* Crowbar gives each argument of a test a size of 100. A [map] divides it
   by its number of arguments, and a [list] halves it at each element; when
   it falls to 1, a generator gives its smallest value (0, false, 'a', an
   empty string). Values deep in a structure are drawn with [let*], which
   takes only 1 from the size, and lists with [up_to], so that they are as
   varied as those at the top. *)
let ( let* ) = dynamic_bind

(* [n] values of [gen]. *)
let rec repeat n gen =
  if n <= 0
  then const []
  else
    let* x = gen in
    map [repeat (n - 1) gen] (fun l -> x :: l)

(* From [min] to [max] values of [gen], any number equally likely. *)
let up_to ?(min = 0) max gen =
  let* n = range ~min (max - min + 1) in
  repeat n gen

(* [up_to], printed as a list with [pp]. *)
let list_of pp ?min max gen = with_printer (pp_list pp) (up_to ?min max gen)

(* One of the characters of [chars], all equally likely. *)
let one_of chars =
  with_printer pp_char (map [range (String.length chars)] (String.get chars))

let chars_between lo hi = String.init (hi - lo + 1) (fun i -> Char.chr (lo + i))
let string_of_list l = String.of_seq (List.to_seq l)

let string_of ?(min = 0) char =
  with_printer pp_string (map [up_to ~min 16 char] string_of_list)

let string1_of char = string_of ~min:1 char
let digits = chars_between 0x30 0x39
let letters = chars_between 0x41 0x5a ^ chars_between 0x61 0x7a

(* tchar (RFC 9110 section 5.6.2). *)
let tchars = "!#$%&'*+-.^_`|~" ^ digits ^ letters
let token = string1_of (one_of tchars)

(* [n] made a position in a string of [length] bytes, whatever its sign. *)
let position n length =
  let non_negative = n land max_int in
  non_negative mod (length + 1)

(* Edits of a string: bytes inserted, or deleted, at some positions. *)
let edits =
  let pp_edit ppf (n, insert) =
    match insert with
    | Some c -> pp ppf "insert %C at %d" c n
    | None -> pp ppf "delete at %d" n
  in
  with_printer (pp_list pp_edit)
    (up_to ~min:1 4 (pair (range 0x10000) (option char)))

let edit s (n, insert) =
  let i = position n (String.length s) in
  let before = String.sub s 0 i
  and after = String.sub s i (String.length s - i) in
  match insert with
  | Some c -> before ^ String.make 1 c ^ after
  | None when after = "" -> before
  | None -> before ^ String.sub after 1 (String.length after - 1)

(* {1 Entity tags} *)

module Entity_tag = Ocsigen_http.Header.Entity_tag

(* etagc (RFC 9110 section 8.8.3): any visible byte but the double quote, and
   obs-text. *)
let etagc = "!" ^ chars_between 0x23 0x7e ^ chars_between 0x80 0xff
let not_etagc = chars_between 0x00 0x20 ^ "\"\x7f"

(* The comma, which separates entity tags but may also appear in them, is
   made more frequent. *)
let opaque = string_of (choose [one_of etagc; const ','])
let pp_tag ppf tag = pp ppf "%S" (Entity_tag.to_string tag)

let entity_tag =
  with_printer pp_tag
    (map [bool; opaque] (fun weak opaque -> Entity_tag.make ~weak opaque))

let pp_tags = pp_list pp_tag

(* Whitespace around list elements (RFC 9110 section 5.6.1). *)
let ows =
  with_printer pp_string (choose [const ""; const " "; const "\t"; const " \t "])

(* List elements that are not entity tags: no quote, comma or star. *)
let junk =
  string1_of
    (one_of
       (String.of_seq
          (Seq.filter
             (fun c -> not (String.contains "\",*" c))
             (String.to_seq etagc)
          )
       )
    )

type element = Tag of Entity_tag.t | Junk of string | Empty

let pp_element ppf = function
  | Tag t -> pp_tag ppf t
  | Junk j -> pp ppf "junk %S" j
  | Empty -> pp ppf "empty"

(* An element of a list, with the whitespace around it. *)
let pp_spaced ppf (before, element, after) =
  pp ppf "%S %a %S" before pp_element element after

let element =
  with_printer pp_spaced
    (let* before = ows in
     let* element =
       choose
         [ map [entity_tag] (fun t -> Tag t)
         ; map [junk] (fun j -> Junk j)
         ; const Empty
         ]
     in
     map [ows] (fun after -> before, element, after)
    )

let elements = list_of pp_spaced 6 element

let text (before, element, after) =
  before
  ^ ( match element with
    | Tag t -> Entity_tag.to_string t
    | Junk j -> j
    | Empty -> ""
    )
  ^ after

(* A list of entity tags with bytes inserted or deleted, so that the parser
   goes past its first checks. *)
let damaged_list =
  with_printer pp_string
    (let* elements = elements in
     map [edits] (fun edits ->
         List.fold_left edit (String.concat "," (List.map text elements)) edits
     )
    )

let () =
  add_test ~name:"Entity_tag.parse_list never fails"
    [choose [list bytes; map [damaged_list] (fun s -> [s])]]
    (fun values -> ignore (Entity_tag.parse_list values));
  (* The entity tags of a list are read, in order, whatever the whitespace,
     the empty elements, the elements that are not entity tags, and the lines
     the list is written on. *)
  add_test ~name:"Entity_tag.parse_list reads the tags of a list"
    [elements; bool] (fun elements one_per_line ->
      let texts = List.map text elements in
      let values = if one_per_line then texts else [String.concat "," texts] in
      let expected =
        List.filter_map
          (function _, Tag t, _ -> Some t | _, (Junk _ | Empty), _ -> None)
          elements
      in
      match Entity_tag.parse_list values with
      | `Tags parsed -> check_eq ~pp:pp_tags expected parsed
      | `Any -> fail "*"
  );
  (* Valid opaque tags are made frequent, and so are those with a single byte
     that is most often invalid, which would catch a slip in one character
     class. *)
  add_test ~name:"Entity_tag.make accepts exactly etagc"
    [ bool
    ; choose
        [ bytes
        ; opaque
        ; (let* a = opaque in
           let* c = choose [char; one_of not_etagc] in
           map [opaque] (fun b -> a ^ String.make 1 c ^ b)
          )
        ]
    ]
    (fun weak s ->
      let valid = String.for_all (String.contains etagc) s in
      match Entity_tag.make ~weak s with
      | tag ->
          check_eq ~pp:pp_bool true valid;
          check_eq ~pp:pp_string s tag.opaque
      | exception Invalid_argument _ -> check_eq ~pp:pp_bool false valid
    );
  (* Equal opaque tags are made frequent. *)
  add_test ~name:"Entity_tag comparisons"
    [bool; bool; choose [pair opaque opaque; map [opaque] (fun o -> o, o)]]
    (fun weak1 weak2 (opaque1, opaque2) ->
      let a = Entity_tag.make ~weak:weak1 opaque1
      and b = Entity_tag.make ~weak:weak2 opaque2 in
      check_eq ~pp:pp_bool (opaque1 = opaque2) (Entity_tag.weak_equal a b);
      check_eq ~pp:pp_bool
        (opaque1 = opaque2 && (not weak1) && not weak2)
        (Entity_tag.strong_equal a b)
    )

(* {1 Dates} *)

let seconds_per_year = 365.2425 *. 86400.

let long_day_names =
  [| "Sunday"
   ; "Monday"
   ; "Tuesday"
   ; "Wednesday"
   ; "Thursday"
   ; "Friday"
   ; "Saturday"
  |]

let gmtime = Ocsigen_base.Lib.Date.gmtime
let month_name = Ocsigen_base.Lib.Date.name_of_month
let day_name i = String.sub long_day_names.(i) 0 3
let pp_time ppf t = pp ppf "%.0f (%s)" t (Ocsigen_base.Lib.Date.to_string t)

(* Times in whole seconds from 1970 to 9999, when the preferred format has a
   four-digit year, made of days and seconds to stay within 31-bit integers.
   The years up to 2100, and the days around the leap days of 2000 and 2100,
   are made frequent. *)
let time =
  let of_day day second = (Float.of_int day *. 86400.) +. Float.of_int second in
  with_printer pp_time
    (choose
       [ map [range 2932897; range 86400] of_day
       ; map [range 47482; range 86400] of_day
       ; map
           [ choose [const 11016; const 11017; const 47540; const 47541]
           ; range 86400
           ]
           of_day
       ]
    )

let rfc850 t =
  let tm = gmtime t in
  Printf.sprintf "%s, %02d-%s-%02d %02d:%02d:%02d GMT"
    long_day_names.(tm.tm_wday)
    tm.tm_mday (month_name tm.tm_mon) (tm.tm_year mod 100) tm.tm_hour tm.tm_min
    tm.tm_sec

let asctime t =
  let tm = gmtime t in
  Printf.sprintf "%s %s %2d %02d:%02d:%02d %04d" (day_name tm.tm_wday)
    (month_name tm.tm_mon) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
    (tm.tm_year + 1900)

let pp_date ppf = function Some t -> pp_time ppf t | None -> pp ppf "invalid"
let is_leap year = (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0

let days_in_month year month =
  match month with
  | 1 -> if is_leap year then 29 else 28
  | 3 | 5 | 8 | 10 -> 30
  | _ -> 31

(* The time of the [day] of [month] (from 0) of [year], at [second] of the
   day, counted without Date: the days of the years, of the months and the
   leap days since 1970. A February 29 of a year that is not a leap one is
   March 1. *)
let time_of_date ~year:y ~month ~day ~second =
  let leap_days_before y = ((y - 1) / 4) - ((y - 1) / 100) + ((y - 1) / 400) in
  let rec days_before_month m =
    if m = 0 then 0 else days_in_month y (m - 1) + days_before_month (m - 1)
  in
  let days =
    (365 * (y - 1970))
    + leap_days_before y - leap_days_before 1970 + days_before_month month + day
    - 1
  in
  (Float.of_int days *. 86400.) +. Float.of_int second

(* A date in one of the three formats, with bytes inserted or deleted, so
   that the parser goes past its first checks. *)
let damaged_date =
  with_printer pp_string
    (map
       [ time
       ; choose
           [const Ocsigen_base.Lib.Date.to_string; const rfc850; const asctime]
       ; edits
       ]
       (fun t format edits -> List.fold_left edit (format t) edits)
    )

let () =
  add_test ~name:"Date.parse never fails"
    [choose [bytes; damaged_date]]
    (fun s -> ignore (Ocsigen_http.Header.Date.parse s));
  add_test ~name:"Date.parse reads the preferred format" [time] (fun t ->
      check_eq ~pp:pp_date (Some t)
        (Ocsigen_http.Header.Date.parse (Ocsigen_base.Lib.Date.to_string t))
  );
  add_test ~name:"Date.parse reads the asctime format" [time] (fun t ->
      check_eq ~pp:pp_date (Some t) (Ocsigen_http.Header.Date.parse (asctime t))
  );
  (* A two-digit year is the latest year with these digits that does not put
     the date more than 50 years after [now] (RFC 9110 section 5.6.7). [now]
     is up to 150 years before or after the date, so that the year may be in
     another century, and a February 29 may fall on a year that is not a leap
     one: the date is then invalid. *)
  add_test ~name:"Date.parse reads the RFC 850 format"
    [time; range 600]
    (fun t half_years ->
      let now =
        t +. (Float.of_int (half_years - 300) *. seconds_per_year /. 2.)
      in
      let tm = gmtime t in
      let time_in y =
        time_of_date ~year:y ~month:tm.tm_mon ~day:tm.tm_mday
          ~second:(Float.to_int (Float.rem t 86400.))
      in
      (* Two hundred years after the one of [t] is too late. *)
      let rec latest y =
        if time_in y <= now +. (50. *. seconds_per_year)
        then y
        else latest (y - 100)
      in
      let y = latest (tm.tm_year + 1900 + 200) in
      check_eq ~pp:pp_date
        ( if tm.tm_mon = 1 && tm.tm_mday = 29 && not (is_leap y)
          then None
          else Some (time_in y)
        )
        (Ocsigen_http.Header.Date.parse ~now (rfc850 t))
    );
  (* Fields in wide ranges: a date is read iff its fields are valid, and then
     it is the time with these fields. The day name is not checked against
     the date. *)
  add_test ~name:"Date.parse checks the fields"
    [ range 7
    ; range 40
    ; range 13
    ; range ~min:1970 8030
    ; range 100
    ; range 100
    ; range 100
    ]
    (fun weekday day month year hour minute second ->
      let s =
        Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" (day_name weekday)
          day
          (if month = 12 then "Foo" else month_name month)
          year hour minute second
      in
      let valid =
        month < 12 && day >= 1
        && day <= days_in_month year month
        && hour < 24 && minute < 60 && second <= 60
      in
      match Ocsigen_http.Header.Date.parse s with
      | None -> check_eq ~pp:pp_bool false valid
      | Some t ->
          check_eq ~pp:pp_bool true valid;
          (* Second 60 is read as the first second of the next minute. *)
          let tm = gmtime (if second = 60 then t -. 1. else t) in
          check_eq ~pp:pp_int (year - 1900) tm.tm_year;
          check_eq ~pp:pp_int month tm.tm_mon;
          check_eq ~pp:pp_int day tm.tm_mday;
          check_eq ~pp:pp_int hour tm.tm_hour;
          check_eq ~pp:pp_int minute tm.tm_min;
          check_eq ~pp:pp_int (min second 59) tm.tm_sec
    )

(* {1 Request line and header fields} *)

let pp_version ppf version = pp ppf "%s" (Http.Version.to_string version)
let version = with_printer pp_version (choose [const `HTTP_1_0; const `HTTP_1_1])
let reg_name = string1_of (one_of (letters ^ digits ^ "._-"))

let ipv4 =
  with_printer pp_string
    (map
       [range 256; range 256; range 256; range 256]
       (fun a b c d -> Printf.sprintf "%d.%d.%d.%d" a b c d)
    )

let ipv6 =
  with_printer pp_string
    (map [int32; int32; int32; int32] (fun a b c d ->
         "[" ^ Ipaddr.V6.to_string (Ipaddr.V6.of_int32 (a, b, c, d)) ^ "]"
     )
    )

let port =
  with_printer pp_string
    (choose [const ""; map [range 65536] (fun p -> ":" ^ string_of_int p)])

let host_name = with_printer pp_string (choose [reg_name; ipv4; ipv6])

(* A Host value: empty, or a host name with an optional port. *)
let host =
  with_printer pp_string (choose [const ""; map [host_name; port] ( ^ )])

(* Bytes made mostly of those that delimit a host and its port, and of
   digits, which reach the parts of the parser that random bytes do not. *)
let authority_like =
  let chars =
    string_of (choose [one_of "[]:"; one_of (digits ^ "abcdef."); char])
  in
  (* IPv6 literals too, valid or followed by such bytes, so that the port
     after a closing bracket is read. *)
  with_printer pp_string
    (choose
       [ chars
       ; map [ipv6; port] ( ^ )
       ; (let* address = ipv6 in
          map [chars] (( ^ ) address)
         )
       ]
    )

(* "http://" or "https://", each letter in either case. *)
let scheme =
  with_printer pp_string
    (map
       [choose [const "http://"; const "https://"]; int]
       (fun scheme bits ->
         String.mapi
           (fun i c ->
             if (bits lsr i) land 1 = 1 then Char.uppercase_ascii c else c
           )
           scheme
       )
    )

(* A character that a host cannot have. *)
let bad_char = one_of " ,;%@\"<>{}|\\^`\x00\r\n\t\x7f\xe9"

let origin_target =
  with_printer pp_string
    (map [string_of (one_of (letters ^ digits ^ "/?=&%"))] (( ^ ) "/"))

let pp_check ppf = function
  | Ok () -> pp ppf "Ok"
  | Error reason -> pp ppf "Error %s" reason

let check_host version host ~target =
  Ocsigen_http.Http1.check_host version
    (Http.Header.of_list ["Host", host])
    ~target

let refused what = function Ok () -> failf "%s accepted" what | Error _ -> ()

(* field-vchar, SP and HTAB (RFC 9110 section 5.5), and the other bytes. *)
let field_value_chars = "\t" ^ chars_between 0x20 0x7e ^ chars_between 0x80 0xff
let control_chars = chars_between 0x00 0x08 ^ chars_between 0x0a 0x1f ^ "\x7f"

(* A field value, and whether it is valid: half of them have one control
   character. *)
let field_value =
  let value = string_of (one_of field_value_chars) in
  with_printer
    (fun ppf (value, valid) ->
      pp ppf "%S (%s)" value (if valid then "valid" else "invalid")
    )
    (choose
       [ map [value] (fun v -> v, true)
       ; (let* a = value in
          let* c = one_of control_chars in
          map [value] (fun b -> a ^ String.make 1 c ^ b, false)
         )
       ]
    )

(* [s] without the empty lines that may come before a request line: CRLF, or
   a bare LF (RFC 9112 section 2.2). *)
let rec without_empty_lines s =
  if String.starts_with ~prefix:"\r\n" s
  then without_empty_lines (String.sub s 2 (String.length s - 2))
  else if String.starts_with ~prefix:"\n" s
  then without_empty_lines (String.sub s 1 (String.length s - 1))
  else s

let () =
  (* Host values and request targets that look like an authority, so that
     the parser of the host and the port gets arbitrary bytes, also after the
     scheme of an absolute-form target. Most often there is one Host field,
     which lets the request reach the parsers; several, or none, are
     possible. *)
  add_test ~name:"Http1.check_host never fails"
    [ version
    ; with_printer (pp_list pp_string)
        (choose
           [ map [authority_like] (fun host -> [host])
           ; map [authority_like] (fun host -> [host])
           ; up_to 3 authority_like
           ]
        )
    ; choose
        [ bytes
        ; (let* scheme = scheme in
           let* authority = authority_like in
           map [origin_target] (fun path -> scheme ^ authority ^ path)
          )
        ]
    ]
    (fun version hosts target ->
      ignore
        (Ocsigen_http.Http1.check_host version
           (Http.Header.of_list (List.map (fun host -> "Host", host) hosts))
           ~target
        )
    );
  add_test ~name:"Http1.check_host accepts valid hosts"
    [version; host; origin_target] (fun version host target ->
      check_eq ~pp:pp_check (Ok ()) (check_host version host ~target)
  );
  add_test ~name:"Http1.check_host accepts valid absolute targets"
    [version; host; scheme; host_name; port; origin_target]
    (fun version host scheme authority port path ->
      check_eq ~pp:pp_check (Ok ())
        (check_host version host ~target:(scheme ^ authority ^ port ^ path))
  );
  add_test ~name:"Http1.check_host refuses invalid hosts"
    [version; reg_name; bad_char; reg_name; origin_target]
    (fun version before c after target ->
      refused "invalid host"
        (check_host version (before ^ String.make 1 c ^ after) ~target)
  );
  add_test ~name:"Http1.check_host refuses ports over 65535"
    [version; reg_name; range ~min:65536 1_000_000; origin_target]
    (fun version name port target ->
      refused "invalid port"
        (check_host version (name ^ ":" ^ string_of_int port) ~target)
    );
  (* A method is read iff it is a token after the empty lines. *)
  add_test ~name:"Http1.request_method"
    [ list
        (with_printer pp_string (choose [const "\r\n"; const "\n"; const "\r"]))
    ; choose [token; bytes]
    ]
    (fun lines rest ->
      let s = String.concat "" lines ^ rest in
      let name = without_empty_lines s in
      check_eq ~pp:(pp_option pp_string)
        ( if name <> "" && String.for_all (String.contains tchars) name
          then Some name
          else None
        )
        (Option.map Http.Method.to_string
           (Ocsigen_http.Http1.request_method (Http.Method.of_string s))
        )
    );
  add_test ~name:"Http1.valid_field_values"
    [ list_of
        (fun ppf (name, (value, valid)) ->
          pp ppf "%s: %S (%s)" name value (if valid then "valid" else "invalid")
        )
        ~min:1 4 (pair token field_value)
    ]
    (fun fields ->
      check_eq ~pp:pp_bool
        (List.for_all (fun (_, (_, valid)) -> valid) fields)
        (Ocsigen_http.Http1.valid_field_values
           (Http.Header.of_list
              (List.map (fun (name, (value, _)) -> name, value) fields)
           )
        )
    )

(* {1 Responses} *)

type chunking =
  { sizes : int list  (** The sizes of the chunks, cycled. *)
  ; uppercase : bool  (** Whether the sizes are written in uppercase. *)
  ; extension : bool  (** Whether the chunks have an extension. *)
  ; trailer : bool  (** Whether the last chunk is followed by a trailer. *)
  }

(* The content of a response, and how it is framed. *)
type content =
  | No_content of (string * string) list
      (** Status 204 or 304: no content, whatever these framing fields say. *)
  | Length of string  (** With Content-Length. *)
  | Chunked of string * chunking

type response =
  { interim : int option  (** A 1xx response before this one. *)
  ; status : int
  ; headers : (string * string) list
  ; close : bool  (** Whether it says Connection: close. *)
  ; content : content
  }

let pp_response ppf r =
  pp ppf "%a %d [%s]%s %s" (pp_option pp_int) r.interim r.status
    (String.concat "; " (List.map (fun (n, v) -> n ^ ": " ^ v) r.headers))
    (if r.close then " close" else "")
    ( match r.content with
    | No_content framing ->
        Printf.sprintf "no content [%s]"
          (String.concat "; " (List.map (fun (n, v) -> n ^ ": " ^ v) framing))
    | Length body -> Printf.sprintf "length %S" body
    | Chunked (body, {sizes; uppercase; extension; trailer}) ->
        Printf.sprintf "chunked %S [%s]%s%s%s" body
          (String.concat "; " (List.map string_of_int sizes))
          (if uppercase then " uppercase" else "")
          (if extension then " extension" else "")
          (if trailer then " trailer" else "")
    )

(* Field names that do not change the framing, and values without line ends
   nor whitespace at their ends, which Raw_http drops. *)
let pp_field ppf (n, v) = pp ppf "%S: %S" n v

let field =
  with_printer pp_field
    (let* name = string1_of (one_of (chars_between 0x61 0x7a)) in
     map
       [string_of (one_of (chars_between 0x21 0x7e))]
       (fun value -> "x-" ^ name, value)
    )

(* Sizes of one to three hexadecimal digits. *)
let chunk_size =
  with_printer pp_int
    (choose [range ~min:1 15; range ~min:16 300; const 255; const 256])

let chunking =
  let* sizes = up_to ~min:1 4 chunk_size in
  let* uppercase = bool in
  let* extension = bool in
  map [bool] (fun trailer -> {sizes; uppercase; extension; trailer})

(* Up to 384 bytes, so that a chunk may need three hexadecimal digits. *)
let body = map [up_to 6 bytes] (String.concat "")

(* The status 204 and 304 have no content, whatever the fields say: they get
   a Content-Length or a Transfer-Encoding field, as the other statuses do,
   or none for an empty body, but no content. *)
let response =
  with_printer pp_response
    (let* interim =
       option (with_printer pp_int (choose [const 100; const 103]))
     in
     let* status =
       choose
         [ range ~min:200 400
         ; range ~min:200 400
         ; range ~min:200 400
         ; const 204
         ; const 304
         ]
     in
     let* headers = up_to 3 field in
     let* close = bool in
     let* body = body in
     map
       [option chunking]
       (fun chunking ->
         let content =
           match status, chunking with
           | (204 | 304), Some _ -> No_content ["Transfer-Encoding", "chunked"]
           | (204 | 304), None when body = "" -> No_content []
           | (204 | 304), None ->
               No_content ["Content-Length", string_of_int (String.length body)]
           | _, Some chunking -> Chunked (body, chunking)
           | _, None -> Length body
         in
         {interim; status; headers; close; content}
       )
    )

let responses = list_of pp_response ~min:1 4 response

(* [body] in chunks as [chunking] says, then the last chunk. *)
let chunked body {sizes; uppercase; extension; trailer} =
  let buffer = Buffer.create (String.length body * 2) in
  let extension = if extension then ";a=\"b;c\"" else "" in
  let rec add pos = function
    | [] -> add pos sizes
    | size :: rest ->
        if pos < String.length body
        then (
          let n = min size (String.length body - pos) in
          Printf.bprintf buffer "%s%s\r\n%s\r\n"
            (if uppercase then Printf.sprintf "%X" n else Printf.sprintf "%x" n)
            extension (String.sub body pos n);
          add (pos + n) rest
        )
  in
  add 0 sizes;
  Printf.bprintf buffer "0%s\r\n%s\r\n" extension
    (if trailer then "X-Trailer: 1\r\n" else "");
  Buffer.contents buffer

let field_lines fields =
  String.concat ""
    (List.map (fun (n, v) -> Printf.sprintf "%s: %s\r\n" n v) fields)

type part =
  {text : string; parsed : Raw_http.http_response; final : bool; closes : bool}

(* The responses of [r] as they are sent, with what Raw_http must read. *)
let encode r =
  let interim =
    match r.interim with
    | Some code ->
        [ { text = Printf.sprintf "HTTP/1.1 %d X\r\n\r\n" code
          ; parsed = {status = code; headers = []; body = ""}
          ; final = false
          ; closes = false
          }
        ]
    | None -> []
  in
  let framing, body, content =
    match r.content with
    | No_content framing -> framing, "", ""
    | Length body ->
        ["Content-Length", string_of_int (String.length body)], body, body
    | Chunked (body, chunking) ->
        ["Transfer-Encoding", "chunked"], body, chunked body chunking
  in
  let fields =
    r.headers @ (if r.close then ["Connection", "close"] else []) @ framing
  in
  interim
  @ [ { text =
          Printf.sprintf "HTTP/1.1 %d X\r\n%s\r\n%s" r.status
            (field_lines fields) content
      ; parsed = {status = r.status; headers = fields; body}
      ; final = true
      ; closes = r.close
      }
    ]

(* The bytes of [parts], as they are sent. *)
let wire parts = String.concat "" (List.map (fun p -> p.text) parts)

(* Bytes close to a response: a status line, fields that may set the
   framing, validly or not, and content that may look like chunks. *)
let near_response =
  (* A field line, given the content that follows the head. *)
  let line s = const (fun _ -> s) in
  let right_length =
    const (fun content ->
        "Content-Length: " ^ string_of_int (String.length content)
    )
  in
  let chunked = line "Transfer-Encoding: chunked" in
  let framing_field =
    choose
      [ right_length
      ; map [string_of (one_of digits)] (fun d _ -> "Content-Length: " ^ d)
      ; map [bytes] (fun v _ -> "Content-Length: " ^ v)
      ; chunked
      ; map [bytes] (fun v _ -> "Transfer-Encoding: " ^ v)
      ; line "Connection: close"
      ; map [field] (fun (name, value) _ -> name ^ ": " ^ value)
      ; map [bytes] (fun s _ -> s)
      ]
  in
  (* A chunk whose size and ending are most often the right ones. *)
  let chunk =
    let* data = bytes in
    let n = String.length data in
    let* size =
      choose
        [ const (Printf.sprintf "%x" n)
        ; const (Printf.sprintf "%X" n)
        ; string1_of (one_of (digits ^ "abcdefABCDEF;= "))
        ]
    in
    map
      [choose [const "\r\n"; const "\r\n"; bytes]]
      (fun ending -> size ^ "\r\n" ^ data ^ ending)
  in
  (* Chunks, most often ended by the last chunk, or any bytes. *)
  let content =
    choose
      [ (let* chunks = up_to 3 chunk in
         map
           [choose [const "0\r\n\r\n"; const "0\r\n\r\n"; bytes]]
           (fun last -> String.concat "" chunks ^ last)
        )
      ; map [up_to 4 bytes] (String.concat "")
      ]
  in
  with_printer pp_string
    (let* version = choose [const "HTTP/1.1 "; const "HTTP/1.0 "; bytes] in
     let* status = choose [range ~min:100 500; range 1000] in
     (* The first field sets the framing, the others may change it. *)
     let* first = choose [right_length; chunked; framing_field] in
     let* fields =
       map [up_to 3 framing_field] (fun others -> first :: others)
     in
     map [content] (fun content ->
         version ^ string_of_int status ^ " X\r\n"
         ^ String.concat "" (List.map (fun f -> f content ^ "\r\n") fields)
         ^ "\r\n" ^ content
     )
    )

let pp_raw_response ppf {Raw_http.status; headers; body} =
  pp ppf "%d [%s] %S" status
    (String.concat "; " (List.map (fun (n, v) -> n ^ "=" ^ v) headers))
    body

let pp_framing ppf = function
  | Raw_http.Complete {close} -> pp ppf "complete (close %b)" close
  | Incomplete -> pp ppf "incomplete"
  | Unframed -> pp ppf "unframed"

(* [framing s] says that [s] is complete iff [responses s] reads it to the
   end, the last response being a final one. *)
let check_framing s =
  let parsed, rest = Raw_http.responses s in
  let ends_final =
    match List.rev parsed with
    | {Raw_http.status; _} :: _ -> status / 100 <> 1
    | [] -> false
  in
  check_eq ~pp:pp_bool
    (rest = "" && ends_final)
    ( match Raw_http.framing s with
    | Complete _ -> true
    | Incomplete | Unframed -> false
    )

(* The first [n] elements of [l], and the others. *)
let split n l =
  List.filteri (fun i _ -> i < n) l, List.filteri (fun i _ -> i >= n) l

(* A place in a sequence of responses: anywhere, or at the end of one of
   them, which a cut anywhere would seldom hit. *)
type place = Anywhere of int | Boundary of int

let place =
  with_printer
    (fun ppf -> function
      | Anywhere n -> pp ppf "anywhere %d" n
      | Boundary n -> pp ppf "boundary %d" n
    )
    (choose [map [int] (fun n -> Anywhere n); map [int] (fun n -> Boundary n)])

let offset parts = function
  | Anywhere n -> position n (String.length (wire parts))
  | Boundary n ->
      let before, _ = split (position n (List.length parts)) parts in
      String.length (wire before)

let () =
  add_test ~name:"Raw_http.framing agrees with responses, near responses"
    [list_of pp_string ~min:1 3 near_response; bool]
    (fun responses closed ->
      let s = String.concat "" responses in
      ignore (Raw_http.responses ~closed s);
      check_framing s
    );
  (* Cut anywhere, a sequence of responses gives its complete responses, the
     rest of the bytes, and a framing that says whether it ends just after a
     final response. *)
  add_test ~name:"Raw_http.responses reads the complete responses"
    [responses; place] (fun responses cut ->
      let parts = List.concat_map encode responses in
      let s = wire parts in
      let cut = offset parts cut in
      (* The parts that end before [cut], and the last one with its end. *)
      let rec complete pos last = function
        | part :: rest when pos + String.length part.text <= cut ->
            let stop = pos + String.length part.text in
            let parts, last = complete stop (Some (stop, part)) rest in
            part :: parts, last
        | _ -> [], last
      in
      let expected, last = complete 0 None parts in
      let parsed, rest = Raw_http.responses (String.sub s 0 cut) in
      check_eq ~pp:(pp_list pp_raw_response)
        (List.map (fun p -> p.parsed) expected)
        parsed;
      let stop = match last with Some (stop, _) -> stop | None -> 0 in
      check_eq ~pp:pp_string (String.sub s stop (cut - stop)) rest;
      check_eq ~pp:pp_framing
        ( match last with
        | Some (stop, {final = true; closes; _}) when stop = cut ->
            Complete {close = closes}
        | Some _ | None -> Incomplete
        )
        (Raw_http.framing (String.sub s 0 cut))
  );
  (* Bytes inserted or deleted in a sequence of responses, after the end of
     one of them: the responses before are still read, each response being
     framed by its own bytes, and the framing agrees with the responses that
     are read. *)
  add_test ~name:"Raw_http.responses reads responses before edited bytes"
    [responses; int; edits] (fun responses kept edits ->
      let parts = List.concat_map encode responses in
      let before, after = split (position kept (List.length parts)) parts in
      let s = wire before ^ List.fold_left edit (wire after) edits in
      let parsed, _ = Raw_http.responses s in
      check_eq ~pp:(pp_list pp_raw_response)
        (List.map (fun p -> p.parsed) before)
        (fst (split (List.length before) parsed));
      check_framing s
  );
  (* With the connection closed, a response without length takes the rest of
     the bytes. *)
  add_test ~name:"Raw_http.responses reads a response to the end"
    [ choose [range ~min:200 4; range ~min:205 99; range ~min:305 295]
    ; list_of pp_field 3 field
    ; bytes
    ]
    (fun status headers body ->
      let s =
        Printf.sprintf "HTTP/1.1 %d X\r\n%s\r\n%s" status (field_lines headers)
          body
      in
      check_eq ~pp:(pp_list pp_raw_response)
        [{Raw_http.status; headers; body}]
        (fst (Raw_http.responses ~closed:true s))
    )
