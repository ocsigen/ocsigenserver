The echo server of the differential tests (see test/differential/README.md)
answers each request with the request as Ocsigen Server understood it.
Two of them are started here, and compared with httpdiff.

  $ . ../server-test-helpers.sh
  $ free_ports 3
  $ mkdir -p a/log b/log
  $ (cd a && exec ../../http-echo/echo.exe "$PORT1") >a.log 2>&1 &
  $ A=$!
  $ (cd b && exec ../../http-echo/echo.exe "$PORT2") >b.log 2>&1 &
  $ B=$!
  $ trap 'stop_server $A a/local.cmd; stop_server $B b/local.cmd' EXIT
  $ wait_server $A a.log a/local.cmd "http://127.0.0.1:$PORT1/"
  $ wait_server $B b.log b/local.cmd "http://127.0.0.1:$PORT2/"
  $ cat > corpus.txt <<'CORPUS'
  > order-and-repeats "GET /a%20b?c HTTP/1.1\r\nHost: h\r\nZ: 1\r\nA: 2\r\nZ: 3\r\n\r\n"
  > body "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\n\r\nab"
  > chunked "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nab\r\n0\r\n\r\n"
  > http-1.0 "GET / HTTP/1.0\r\n\r\n"
  > pipelined "GET /1 HTTP/1.1\r\nHost: h\r\n\r\nGET /2 HTTP/1.1\r\nHost: h\r\n\r\n"
  > two-hosts "GET / HTTP/1.1\r\nHost: h\r\nHost: i\r\n\r\n"
  > CORPUS

A server that cannot be asked is reported, and makes the run fail. Nothing
listens on the third port. It is asked before the other cases, so that
another process has little time to take it.

  $ ../differential/httpdiff.exe run --case corpus/body \
  >   --target "a=127.0.0.1:$PORT1" --target "down=127.0.0.1:$PORT3" corpus.txt
  == corpus/body: down: [failed: Connection refused]
  == corpus/body: not compared
  1 cases, 0 with disagreements, 1 with failures
  [1]

Two cases of the same name could not be told apart: a file given twice is
refused.

  $ ../differential/httpdiff.exe run --target "a=127.0.0.1:$PORT1" \
  >   corpus.txt corpus.txt
  httpdiff: two cases named corpus/order-and-repeats
  [2]

The headers come in the order they were sent, with their repeats, and the
body without its framing. A rejected request gets the server's own answer.

  $ ../differential/httpdiff.exe show --first-byte 10 --settle 0.5 --idle 2 \
  >   --target "ocsigen=127.0.0.1:$PORT1" \
  >   corpus.txt
  == corpus/order-and-repeats
  -- ocsigen
  "GET" "/a%20b?c" "1.1" ["Host": "h"; "Z": "1"; "A": "2"; "Z": "3"] ""
  [idle]
  == corpus/body
  -- ocsigen
  "POST" "/" "1.1" ["Host": "h"; "Content-Length": "2"] "ab"
  [idle]
  == corpus/chunked
  -- ocsigen
  "POST" "/" "1.1" ["Host": "h"; "Transfer-Encoding": "chunked"] "ab"
  [idle]
  == corpus/http-1.0
  -- ocsigen
  "GET" "/" "1.0" [] ""
  [closed]
  == corpus/pipelined
  -- ocsigen
  "GET" "/1" "1.1" ["Host": "h"] ""
  "GET" "/2" "1.1" ["Host": "h"] ""
  [idle]
  == corpus/two-hosts
  -- ocsigen
  status 400
  [closed]

Two servers that understand requests the same way agree on every case.

  $ ../differential/httpdiff.exe run --first-byte 10 --settle 0.5 --idle 2 \
  >   --target "a=127.0.0.1:$PORT1" \
  >   --target "b=127.0.0.1:$PORT2" corpus.txt
  == corpus/order-and-repeats: agree
  == corpus/body: agree
  == corpus/chunked: agree
  == corpus/http-1.0: agree
  == corpus/pipelined: agree
  == corpus/two-hosts: agree
  6 cases, 0 with disagreements, 0 with failures

A server that writes the hyphens of header names as underscores, as WSGI
does, is declared with --underscore-names: it then disagrees with the others
on a field really sent with an underscore. Server a is declared so here.
Ignoring the field under both its names brings them back together.

  $ printf '%s\n' 'underscore "GET / HTTP/1.1\r\nHost: h\r\nX_A: 1\r\n\r\n"' \
  >   > quirk.txt
  $ ../differential/httpdiff.exe run --first-byte 10 --settle 0.5 --idle 2 \
  >   --target "a=127.0.0.1:$PORT1" --target "b=127.0.0.1:$PORT2" \
  >   --underscore-names a quirk.txt
  == quirk/underscore: 2 groups
    a: "GET" "/" "1.1" ["host": "h"; "x-a": "1"] ""
    b: "GET" "/" "1.1" ["host": "h"; "x_a": "1"] ""
  1 cases, 1 with disagreements, 0 with failures
  $ ../differential/httpdiff.exe run --first-byte 10 --settle 0.5 --idle 2 \
  >   --target "a=127.0.0.1:$PORT1" --target "b=127.0.0.1:$PORT2" \
  >   --underscore-names a --ignore-field X-A --ignore-field X_A quirk.txt
  == quirk/underscore: agree
  1 cases, 0 with disagreements, 0 with failures

A misspelt server name is refused:

  $ ../differential/httpdiff.exe run --target "a=127.0.0.1:$PORT1" \
  >   --underscore-names nosuch quirk.txt
  httpdiff: no target named nosuch
  [2]
