  $ . ../../server-test-helpers.sh
  $ run_server ../deflatemod/test.exe
  ocsigen:main: [WARNING] Command pipe created
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:ext: [INFO] Compiling exclusion regexp $^
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./empty_dir/".
  ocsigen:local-file: [INFO] Testing "./empty_dir/index.html" as possible index.
  ocsigen:local-file: [INFO] No index and no listing
  ocsigen:ext: [INFO] site "missing" does not match url "empty_dir/".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./doesnt_exists.html".
  ocsigen:ext: [INFO] site "missing" does not match url "doesnt_exists.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./missing/page.html".
  ocsigen:ext: [INFO] site found: url "missing/page.html" matches "missing".
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "error.html".
  ocsigen:local-file: [INFO] checking if file error.html can be sent
  ocsigen:local-file: [INFO] Returning "error.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  ocsigen:ext:staticmod: [INFO] Is it a static file?
  ocsigen:local-file: [INFO] Testing "./index.html".
  ocsigen:local-file: [INFO] checking if file index.html can be sent
  ocsigen:local-file: [INFO] Returning "./index.html".
  ocsigen:ext: [INFO] host found! local-test:0 matches .* 
  application: [WARNING] Command received: shutdown

Without Accept-Encoding the response is not compressed:

  $ curl_ "index.html"
  HTTP/1.1 200 OK
  content-type: text/html; charset=utf-8
  accept-ranges: bytes
  vary: accept-encoding
  server: Ocsigen
  connection: keep-alive
  content-length: 12
  
  Hello world

gzip:

  $ curl_ "index.html" -H "Accept-Encoding: gzip" --compressed
  HTTP/1.1 200 OK
  content-type: text/html; charset=utf-8
  content-encoding: gzip
  vary: accept-encoding
  server: Ocsigen
  connection: keep-alive
  transfer-encoding: chunked
  
  Hello world


deflate (zlib format):

  $ curl_ "index.html" -H "Accept-Encoding: deflate" --compressed
  HTTP/1.1 200 OK
  content-type: text/html; charset=utf-8
  content-encoding: deflate
  vary: accept-encoding
  server: Ocsigen
  connection: keep-alive
  transfer-encoding: chunked
  
  Hello world


zstd:

  $ curl_ "index.html" -H "Accept-Encoding: zstd" --compressed
  HTTP/1.1 200 OK
  content-type: text/html; charset=utf-8
  content-encoding: zstd
  vary: accept-encoding
  server: Ocsigen
  connection: keep-alive
  transfer-encoding: chunked
  
  Hello world


When several codecs are offered, zstd is preferred:

  $ curl_ "index.html" -H "Accept-Encoding: gzip, zstd" --compressed
  HTTP/1.1 200 OK
  content-type: text/html; charset=utf-8
  content-encoding: zstd
  vary: accept-encoding
  server: Ocsigen
  connection: keep-alive
  transfer-encoding: chunked
  
  Hello world


Querying a directory or a non-existing file should give "Not found" without
compression:

  $ mkdir empty_dir && curl_ empty_dir/ --compressed
  HTTP/1.1 404 Not Found
  content-type: text/plain; charset=utf-8
  server: Ocsigen
  connection: keep-alive
  content-length: 16
  
  Error: Not Found
  $ curl_ doesnt_exists.html --compressed
  HTTP/1.1 404 Not Found
  content-type: text/plain; charset=utf-8
  server: Ocsigen
  connection: keep-alive
  content-length: 16
  
  Error: Not Found

A static error page does not answer a range request: it is sent whole, and
compressed as any other response.

  $ curl_ missing/page.html -H "Range: bytes=0-3" -H "Accept-Encoding: gzip" \
  >   --compressed
  HTTP/1.1 404 Not Found
  content-type: text/html; charset=utf-8
  content-encoding: gzip
  vary: accept-encoding
  server: Ocsigen
  connection: keep-alive
  transfer-encoding: chunked
  
  Error page

A response with a Content-Range is never compressed, whatever its status: its
range is one of the uncompressed file. Here, a 416 for an unsatisfiable
range:

  $ curl_ index.html -H "Range: bytes=1000-" -H "Accept-Encoding: gzip"
  HTTP/1.1 416 Range Not Satisfiable
  accept-ranges: bytes
  content-range: bytes */12
  server: Ocsigen
  connection: keep-alive
  content-length: 0
  

The response to HEAD has no body. The compressed body that it would have had
reads a file, and still closes it:

  $ open_files () { curl --unix-socket ./local.sock -s http://local-test/open-files; }
  $ before=$(open_files)
  $ for i in 1 2 3 4 5; do
  >   curl_ index.html -I -H "Accept-Encoding: gzip" >head.out
  > done
  $ grep content-encoding head.out
  content-encoding: gzip
  $ echo "$before" | grep -qE "^[0-9]+$" && test "$(open_files)" = "$before" \
  >   && echo released
  released
