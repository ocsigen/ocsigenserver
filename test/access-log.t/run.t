Accesses are logged in the Apache/nginx Combined Log Format.

  $ . ../server-test-helpers.sh
  $ free_ports 1
  $ mkdir www
  $ printf '<html>hello</html>' > www/index.html

Start the server in serve mode. Access lines go to stdout (redirected here to a
file), with no date/source prefix so the standard format is preserved.

  $ ocsigenserver --serve www --port $PORT1 >server.log 2>&1 &
  $ SERVER_PID=$!
  $ trap 'kill $SERVER_PID 2>/dev/null' EXIT
  $ wait_server $SERVER_PID server.log http://127.0.0.1:$PORT1/

Request a file with a known User-Agent and Referer.

  $ curl -s -o /dev/null --user-agent "test-agent" \
  >   --referer "http://example.test/" http://127.0.0.1:$PORT1/index.html

The access line follows the Combined Log Format:
%h %l %u %t "%r" %>s %b "%{Referer}i" "%{User-agent}i". The timestamp is masked
because it is not reproducible. There is no authenticated user (%u is "-"), and
%b is the response size (18 bytes, from Content-Length).

  $ for _ in $(seq 1 20); do
  >   grep -q 'GET /index.html' server.log && break
  >   sleep 0.5
  > done
  $ grep 'GET /index.html' server.log | sed 's/\[[^]]*\]/[TIME]/'
  127.0.0.1 - - [TIME] "GET /index.html HTTP/1.1" 200 18 "http://example.test/" "test-agent"

A missing file is logged too, with the 404 status and "-" for the absent
Referer and User-Agent.

  $ curl -s -o /dev/null --user-agent "" http://127.0.0.1:$PORT1/nope.html
  $ for _ in $(seq 1 20); do
  >   grep -q 'GET /nope.html' server.log && break
  >   sleep 0.5
  > done
  $ grep 'GET /nope.html' server.log | sed 's/\[[^]]*\]/[TIME]/'
  127.0.0.1 - - [TIME] "GET /nope.html HTTP/1.1" 404 16 "-" "-"

A response to HEAD has no body: its size is 0, though its Content-Length is
that of the file.

  $ curl -s -I -o /dev/null --user-agent "" http://127.0.0.1:$PORT1/index.html
  $ for _ in $(seq 1 20); do
  >   grep -q 'HEAD /index.html' server.log && break
  >   sleep 0.5
  > done
  $ grep 'HEAD /index.html' server.log | sed 's/\[[^]]*\]/[TIME]/'
  127.0.0.1 - - [TIME] "HEAD /index.html HTTP/1.1" 200 0 "-" "-"

The fields that the client gives are escaped, so that they cannot break the
line or act on a terminal: a double quote, a C1 control (CSI), a byte that is
not UTF-8 and a bidirectional override are written \xhh or \", and valid UTF-8
is kept.

  $ curl -s -o /dev/null \
  >   --user-agent "$(printf 'a"b\302\233c\377d\342\200\256e\303\251')" \
  >   http://127.0.0.1:$PORT1/ua.html
  $ for _ in $(seq 1 20); do
  >   grep -q 'GET /ua.html' server.log && break
  >   sleep 0.5
  > done
  $ grep 'GET /ua.html' server.log | sed 's/\[[^]]*\]/[TIME]/'
  127.0.0.1 - - [TIME] "GET /ua.html HTTP/1.1" 404 16 "-" "a\"b\xc2\x9bc\xffd\xe2\x80\xaeeé"
