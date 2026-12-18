The headers of a response announce the framing of its body, whatever other
headers say about its length.

  $ . ../server-test-helpers.sh
  $ mkdir -p log
  $ ../response-framing/test.exe >server.log 2>&1 &
  $ SERVER_PID=$!
  $ trap 'stop_server $SERVER_PID' EXIT
  $ wait_server $SERVER_PID server.log local.sock local.cmd
  $ get () {
  >   curl --unix-socket local.sock -s -i --raw --max-time 10 "$@" \
  >   | grep -viE '^date: ' | tr -d '\r'
  > }

A chunked body with a Content-Range is sent chunked, not as the fixed length
that the Content-Range alone suggests:

  $ get http://x/range-chunked
  HTTP/1.1 206 Partial Content
  content-range: bytes 0-4/10
  server: Ocsigen
  transfer-encoding: chunked
  connection: keep-alive
  
  5
  01234
  0
  

A Content-Length set by the producer is dropped when the body is chunked:

  $ get http://x/length-chunked
  HTTP/1.1 200 OK
  server: Ocsigen
  transfer-encoding: chunked
  connection: keep-alive
  
  5
  hello
  0
  

A fixed-length body with a Content-Range gets its Content-Length:

  $ get http://x/range-fixed
  HTTP/1.1 206 Partial Content
  content-range: bytes 5-9/10
  server: Ocsigen
  content-length: 5
  connection: keep-alive
  
  56789

A Content-Length set by the producer is replaced by the length of a
fixed-length body:

  $ get http://x/length-fixed
  HTTP/1.1 200 OK
  content-length: 5
  server: Ocsigen
  connection: keep-alive
  
  world

A body of unknown length is sent chunked, without the Content-Length set by
its producer, and the connection stays open:

  $ get http://x/unknown-length
  HTTP/1.1 200 OK
  server: Ocsigen
  transfer-encoding: chunked
  connection: keep-alive
  
  7
  unknown
  0
  

HTTP/1.0 has no chunked coding (RFC 9112 section 6.1): a chunked body, or a
body of unknown length, goes to an HTTP/1.0 client without framing header,
and with "Connection: close": its end is the end of the connection.

  $ get --http1.0 http://x/length-chunked
  HTTP/1.1 200 OK
  server: Ocsigen
  connection: close
  
  hello
  $ get --http1.0 http://x/unknown-length
  HTTP/1.1 200 OK
  server: Ocsigen
  connection: close
  
  unknown

Also when the client asks to keep the connection alive. A fixed-length body
keeps it alive:

  $ get --http1.0 -H 'Connection: keep-alive' http://x/length-chunked
  HTTP/1.1 200 OK
  server: Ocsigen
  connection: close
  
  hello
  $ get --http1.0 -H 'Connection: keep-alive' http://x/length-fixed
  HTTP/1.1 200 OK
  content-length: 5
  server: Ocsigen
  connection: keep-alive
  
  world

A Content-Range does not give such a body a Content-Length:

  $ get --http1.0 http://x/range-chunked
  HTTP/1.1 206 Partial Content
  content-range: bytes 0-4/10
  server: Ocsigen
  connection: close
  
  01234

A response to HEAD has the framing headers of the response to GET. To an
HTTP/1.0 client, it has no body to delimit, so the connection stays open:

  $ get -I http://x/unknown-length
  HTTP/1.1 200 OK
  server: Ocsigen
  transfer-encoding: chunked
  connection: keep-alive
  
  $ get --http1.0 -H 'Connection: keep-alive' -I http://x/unknown-length
  HTTP/1.1 200 OK
  server: Ocsigen
  connection: keep-alive
  

The connection stays usable after each of the responses to HTTP/1.1:

  $ curl --unix-socket local.sock -s --max-time 10 http://x/range-chunked \
  >   http://x/length-chunked http://x/range-fixed http://x/length-fixed \
  >   http://x/unknown-length; echo
  01234hello56789worldunknown

A response to HEAD has the headers of the response to GET, framing included,
but no body: on a connection, the next response follows its headers.

  $ ../response-framing/client.exe 'HEAD range-chunked' 'HEAD length-fixed' \
  >   'GET range-fixed' | grep -viE '^date: ' | tr -d '\r'
  HTTP/1.1 206 Partial Content
  content-range: bytes 0-4/10
  server: Ocsigen
  transfer-encoding: chunked
  connection: keep-alive
  
  HTTP/1.1 200 OK
  content-length: 5
  server: Ocsigen
  connection: keep-alive
  
  HTTP/1.1 206 Partial Content
  content-range: bytes 5-9/10
  server: Ocsigen
  content-length: 5
  connection: close
  
  56789

A response with a 204 or 304 status has no body, nor any framing header:

  $ get http://x/no-content
  HTTP/1.1 204 No Content
  server: Ocsigen
  connection: keep-alive
  
  $ get http://x/not-modified
  HTTP/1.1 304 Not Modified
  vary: accept-encoding
  server: Ocsigen
  connection: keep-alive
  

A body that does not have the length its Content-Length announces would make
the client read the next response as the rest of the body, or the rest of the
body as the next response. The connection is closed after it instead, here
before the response to the second request, and the server says why:

  $ framing () {
  >   ../response-framing/client.exe "GET $1" 'GET length-fixed' \
  >   | grep -viE '^(date|etag|last-modified): ' | tr -d '\r'; echo
  > }
  $ framing short-fixed
  HTTP/1.1 200 OK
  server: Ocsigen
  content-length: 10
  connection: keep-alive
  
  short
  
  $ framing long-fixed
  HTTP/1.1 200 OK
  server: Ocsigen
  content-length: 4
  connection: keep-alive
  
  too 
  
  $ framing failing-fixed
  HTTP/1.1 200 OK
  server: Ocsigen
  content-length: 10
  connection: keep-alive
  
  fail
  

So is a file that became shorter than when its response was made:

  $ framing truncated-file
  HTTP/1.1 200 OK
  content-type: text/plain
  accept-ranges: bytes
  vary: accept-encoding
  server: Ocsigen
  content-length: 10
  connection: keep-alive
  
  0123
  

Also when it is compressed, and sent chunked: the compressed body fails with
the file, and does not get its last chunk. Its bytes are not shown:

  $ ../response-framing/client.exe 'GET truncated-file Accept-Encoding:gzip' \
  >   'GET length-fixed' | grep -a -e '^HTTP/' -e '^content-encoding:' \
  >   | tr -d '\r'
  HTTP/1.1 200 OK
  content-encoding: gzip

A chunked body that fails does not get its last chunk:

  $ framing failing-chunked
  HTTP/1.1 200 OK
  server: Ocsigen
  transfer-encoding: chunked
  connection: keep-alive
  
  4
  fail
  

A response without a body is not short:

  $ ../response-framing/client.exe 'HEAD short-fixed' 'GET length-fixed' \
  >   | grep -viE '^date: ' | tr -d '\r'
  HTTP/1.1 200 OK
  server: Ocsigen
  content-length: 10
  connection: keep-alive
  
  HTTP/1.1 200 OK
  content-length: 5
  server: Ocsigen
  connection: close
  
  world

  $ grep -o 'Closing the connection: .*' log/warnings.log
  Closing the connection: the response to GET /short-fixed failed: body ended after 5 of the 10 bytes announced
  Closing the connection: the response to GET /long-fixed failed: body longer than the 4 bytes announced
  Closing the connection: the response to GET /failing-fixed failed: Failure("the body failed")
  Closing the connection: the response to GET /truncated-file failed: body ended after 4 of the 10 bytes announced
  Closing the connection: the response to GET /truncated-file failed: body ended after 4 of the 10 bytes announced
  Closing the connection: the response to GET /failing-chunked failed: Failure("the body failed")
