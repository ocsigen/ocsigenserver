Malformed request lines and header sections (RFC 9112 sections 2 to 5).
They are answered with an error, and the connection is closed.

rawhttp waits up to 10 seconds for the first byte of an answer, so that a
server slowed down by a loaded machine is not taken for one that does not
answer. Where no answer comes, --first-byte 0.5 keeps the test short.

  $ . ./fixture/helpers.sh
  $ start_server
  $ send () { rawhttp send --port "$PORT" --idle 0.5 --status "$@"; }
  $ many () { head -c "$1" /dev/zero | tr '\0' "$2"; }

A line that is not a request line:

  $ printf 'garbage\r\n\r\n' | send --first-byte 0.5
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET\r\nHost: x\r\n\r\n' | send --first-byte 0.5
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET /hello.txt\r\n\r\n' | send --first-byte 0.5
  HTTP/1.1 400 Bad Request
  [closed]

Wrong versions and syntax are rejected. A bare LF does not end a line
(accepting it is optional, section 2.2): the server waits for the rest of the
line, until its <timeout> (30 seconds by default).

  $ printf 'GET /hello.txt HTTP/2.0\r\nHost: x\r\n\r\n' | send
  HTTP/1.1 505 HTTP Version Not Supported
  [closed]
  $ printf 'GET /hello.txt HTTP/9.9\r\nHost: x\r\n\r\n' | send
  HTTP/1.1 505 HTTP Version Not Supported
  [closed]
  $ printf 'GET /hello.txt HTTP/1.1 extra\r\nHost: x\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET  /hello.txt  HTTP/1.1\r\nHost: x\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET /hello.txt HTTP/1.1\nHost: x\n\n' | send
  [idle]
  $ printf 'GET hello.txt HTTP/1.1\r\nHost: x\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]

Header fields: malformed lines are rejected.

  $ printf 'GET /hello.txt HTTP/1.1\r\n Host: x\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET /hello.txt HTTP/1.1\r\nHost: x\r\nX-A: a\rb\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET /hello.txt HTTP/1.1\r\nHost: x\r\n: empty\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET /hello.txt HTTP/1.1\r\nHost: x\r\nX(A): a\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]

A request with whitespace between a field name and the colon must be rejected
with a 400 response (section 5.1).

  $ printf 'GET /hello.txt HTTP/1.1\r\nHost : x\r\n\r\n' | send
  HTTP/1.1 400 Bad Request
  [closed]

A header line without colon and an obsolete line folding (section 5.2):

  $ printf 'GET /hello.txt HTTP/1.1\r\nHost: x\r\nNoColon\r\n\r\n' |
  >   send --first-byte 0.5
  HTTP/1.1 400 Bad Request
  [closed]
  $ printf 'GET /hello.txt HTTP/1.1\r\nHost: x\r\nX-A: a\r\n b\r\n\r\n' |
  >   send --first-byte 0.5
  HTTP/1.1 400 Bad Request
  [closed]

A request target longer than the server accepts is answered with 414 (section
3), and too large header fields with 431 (RFC 9110 section 5.4), both for a
long field and for many fields.

  $ { printf 'GET /'; many 100000 a; printf ' HTTP/1.1\r\nHost: x\r\n\r\n'; } | send
  HTTP/1.1 414 URI Too Long
  [closed]
  $ { printf 'GET /hello.txt HTTP/1.1\r\nHost: x\r\nX-A: '; many 100000 a;
  >   printf '\r\n\r\n'; } | send
  HTTP/1.1 431 Request Header Fields Too Large
  [closed]
  $ { printf 'GET /hello.txt HTTP/1.1\r\nHost: x\r\n';
  >   awk 'BEGIN { for (i = 0; i < 20000; i++) printf "X-A: a\r\n" }';
  >   printf '\r\n'; } | send
  HTTP/1.1 431 Request Header Fields Too Large
  [closed]

The server still works.

  $ alive
  HTTP/1.1 200 OK
