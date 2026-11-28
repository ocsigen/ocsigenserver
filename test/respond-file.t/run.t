Ocsigen.Response.respond_file evaluates the preconditions and the range of
the request it is given according to its method (RFC 9110 13.2.2 and 14.2).
../respond-file/server.ml answers file.txt to every request, whatever its
method.

  $ . ../server-test-helpers.sh
  $ printf 'content' > file.txt
  $ run_server ../respond-file/server.exe
  ocsigen:main: [WARNING] Command pipe created
  application: [WARNING] Command received: shutdown
  $ code () {
  >   curl --unix-socket ./local.sock -s -o /dev/null \
  >     -w '%{http_code} %{size_download}\n' "$@" http://local-test/file
  > }
  $ curl --unix-socket ./local.sock -s -I http://local-test/file \
  >   | tr -d '\r' >headers
  $ LM=$(grep -i '^last-modified:' headers | sed 's/^[^:]*: //')

A false If-None-Match gives 304 to GET and HEAD, and 412 to other methods:

  $ code -H 'If-None-Match: *'
  304 0
  $ code -I -H 'If-None-Match: *'
  304 0
  $ code -X POST -H 'If-None-Match: *'
  412 0

If-Modified-Since applies to GET and HEAD only:

  $ code -H "If-Modified-Since: $LM"
  304 0
  $ code -X POST -H "If-Modified-Since: $LM"
  200 7

A date written on several lines is ignored:

  $ code -H "If-Modified-Since: $LM" -H "If-Modified-Since: $LM"
  200 7

If-Match applies to every method:

  $ code -X POST -H 'If-Match: "other"'
  412 0
  $ code -X POST -H 'If-Match: *'
  200 7

So does If-Unmodified-Since:

  $ code -X POST -H 'If-Unmodified-Since: Thu, 01 Jan 1970 00:00:00 GMT'
  412 0

OPTIONS and TRACE, which neither select nor change a representation, ignore
the conditional headers:

  $ code -X OPTIONS -H 'If-None-Match: *'
  200 7
  $ code -X OPTIONS -H 'If-Match: "other"'
  200 7
  $ code -X TRACE -H 'If-Match: "other"'
  200 7

A range is honoured for GET only, and when it is written on a single line.
HEAD gets the header section of the whole file:

  $ code -H 'Range: bytes=0-2'
  206 3
  $ code -H 'Range: bytes=0-2' -H 'Range: bytes=3-4'
  200 7

An If-Range that does not match makes the whole file sent, and so does one
written on several lines, which cannot match:

  $ OLD='Mon, 01 Jan 2001 00:00:00 GMT'
  $ code -H 'Range: bytes=0-2' -H "If-Range: $OLD"
  200 7
  $ code -H 'Range: bytes=0-2' -H "If-Range: $OLD" -H "If-Range: $OLD"
  200 7
  $ code -X POST -H 'Range: bytes=0-2'
  200 7
  $ curl --unix-socket ./local.sock -s -I -H 'Range: bytes=0-2' \
  >   http://local-test/file | tr -d '\r' | grep -iE '^(HTTP|content-length)'
  HTTP/1.1 200 OK
  content-length: 7

The rules follow the method of the client, even when an extension changes
the method of the request, as Eliom does for HEAD. Under /as-get, the server
takes every request as a GET:

  $ curl --unix-socket ./local.sock -s -I -H 'Range: bytes=0-2' \
  >   http://local-test/as-get | tr -d '\r' | grep -iE '^(HTTP|content-length)'
  HTTP/1.1 200 OK
  content-length: 7
  $ curl --unix-socket ./local.sock -s -o /dev/null -w '%{http_code}\n' \
  >   -X POST -H 'If-None-Match: *' http://local-test/as-get
  412
