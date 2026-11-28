# Property tests of the HTTP parsers

`fuzz.ml` checks properties of the parsers that read HTTP messages, with
[Crowbar](https://github.com/stedolan/crowbar): they never fail on any input,
they read back what the matching printers write, and they accept and refuse
what their documentation says.

- `Ocsigen_http.Header.Entity_tag`: `parse_list` reads the entity tags of a
  list, whatever the whitespace, the empty elements, the elements that are not
  entity tags and the lines, and never fails on such lists with bytes inserted
  or deleted; `make` accepts exactly the characters of an entity
  tag; the weak and strong comparisons follow RFC 9110.
- `Ocsigen_http.Header.Date.parse`: it reads the three date formats for any
  time from 1970 to 9999, with the 50-year rule for two-digit years (the year
  computed separately, also when it is in another century or makes a February
  29 invalid), and reads a date iff its fields are valid. It never fails on
  dates with bytes inserted or deleted.
- `Ocsigen_http.Http1`: `check_host` accepts valid hosts and absolute targets
  (`http` or `https`, in any case) and refuses invalid characters and ports;
  it never fails on Host fields and authorities made mostly of brackets,
  colons and digits. `request_method` reads a method iff it is a token after
  the empty lines. `valid_field_values` refuses exactly the values with a
  control character. (`is_tchar` and `is_field_value_char` are checked on
  every byte by `test/http1`.)
- `Raw_http` (the client of the robustness tests): `responses` reads back
  responses framed by Content-Length or by the chunked coding (chunk sizes of
  one to three hexadecimal digits, extensions, trailers), after 1xx responses,
  with Connection: close, and 204 or 304 responses, whose framing fields give
  no content; cut anywhere, it gives only the complete ones, and
  `framing` says whether the cut falls just after a final response. With
  bytes inserted or deleted after some responses, it still reads those.
  `framing` agrees with it on such edited responses, and on messages close to
  responses, with framing fields that may be wrong.

The properties that check that a function never fails have no other oracle:
they are mostly useful with AFL, which looks for the inputs that reach new
code. Nor do those where `framing` agrees with `responses`: both are built on
the same code, so these only check that they stay consistent. The framing
itself is checked against the responses as they were written.

## Running

`dune test` runs each property on 5000 inputs, in about a second, and
compares the output with `fuzz.expected`: a failure shows as a difference,
with the values that make the property fail. These inputs are always the
same for a given version of OCaml: Crowbar starts from a fixed seed, so that
a failure in `dune test` comes back at each run (the random generator of the
standard library is not the same in OCaml 4 and 5). For other inputs, give a
seed with `-s`, and print it, as Crowbar does not: a failure is reproduced
with the same seed.

```
dune build test/fuzz/fuzz.exe
seed=$(od -An -N4 -tu4 /dev/urandom | tr -d ' ')
echo "seed $seed"
_build/default/test/fuzz/fuzz.exe -r 1000000 -s "$seed"   # a million per property
```

To search until a failure, draw a new seed at each run:

```
while seed=$(od -An -N4 -tu4 /dev/urandom | tr -d ' ') &&
      echo "seed $seed" &&
      _build/default/test/fuzz/fuzz.exe -r 100000 -s "$seed"; do :; done
```

The `-i` option of Crowbar is no substitute: it draws the same input at each
iteration.

When a property fails, Crowbar prints its name and the values it was given.

## AFL

For a guided search with [AFL](https://aflplus.plus/), build in an opam switch
whose compiler instruments the code, such as
`opam switch create 5.4.0+afl ocaml-variants.5.4.0+options ocaml-option-afl`,
with the dependencies of the tests (`opam install . --deps-only --with-test`),
then give AFL a directory with a seed file, out of the source tree:

```
dir=$(mktemp -d)
mkdir "$dir/in" && head -c 512 /dev/urandom > "$dir/in/seed"
afl-fuzz -i "$dir/in" -o "$dir/out" _build/default/test/fuzz/fuzz.exe @@
```

A failing input that AFL finds is in `$dir/out/default/crashes/`: run
`fuzz.exe FILE` to see which property fails, and on which value.
