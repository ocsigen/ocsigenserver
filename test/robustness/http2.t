HTTP/2, which the server speaks over TLS with the clients that offer it.

  $ . fixture/helpers.sh
  $ make_certificate
  $ start_server --tls '<maxrequestbodysize>1kB</maxrequestbodysize>'
  $ URL=https://localhost:$TLS_PORT
  $ h2 () { curl -sk --max-time 20 --noproxy '*' --http2 \
  >   --resolve "*:$TLS_PORT:127.0.0.1" "$@"; }
  $ STATUS='HTTP/%{http_version} %{http_code}\n'

The client and the server agree on the protocol during the TLS handshake. A
client that offers HTTP/1.1 only gets it.

  $ h2 -w "$STATUS" $URL/hello.txt
  hello
  HTTP/2 200
  $ h2 --http1.1 -w "$STATUS" $URL/hello.txt
  hello
  HTTP/1.1 200

A response has none of the headers about the connection, which HTTP/2 forbids.

  $ h2 -D headers -o /dev/null $URL/hello.txt
  $ grep -iE '^(connection|keep-alive|transfer-encoding):' headers
  [1]

Virtual hosts are chosen from the :authority of the request, which stands for
the Host header.

  $ h2 -o /dev/null -w "$STATUS" https://admin.test:$TLS_PORT/
  HTTP/2 401
  $ h2 -w "$STATUS" -u admin:s3cret https://admin.test:$TLS_PORT/
  admin
  HTTP/2 200

HEAD, a missing file, and a compressed response, of unknown length.

  $ h2 -I -o /dev/null -w "$STATUS" $URL/hello.txt
  HTTP/2 200
  $ h2 -o /dev/null -w "$STATUS" $URL/none
  HTTP/2 404
  $ h2 --compressed -w "$STATUS" -o big.txt $URL/compressed/big.txt
  HTTP/2 200
  $ cmp big.txt www/compressed/big.txt

Several requests at once.

  $ h2 --parallel $URL/hello.txt $URL/index.html $URL/hello.txt | sort
  hello
  hello
  index

Revproxy forwards the request over HTTP/1.1.

  $ h2 -w "$STATUS" https://proxy.test:$TLS_PORT/hello.txt
  backend
  HTTP/2 200

The body of a request may have no announced length. The limit on its size
applies all the same.

  $ head -c 2000 /dev/zero > large
  $ h2 -o /dev/null -w "$STATUS" -T - -X POST \
  >   https://proxy.test:$TLS_PORT/hello.txt < large
  HTTP/2 413
  $ h2 -o /dev/null -w "$STATUS" --data-binary @large \
  >   https://proxy.test:$TLS_PORT/hello.txt
  HTTP/2 413

The access log has the version, and the size of the body sent.

  $ sed -n 's/.*"GET \(\/[hn].*\)" \([0-9]* [0-9]*\) "-".*/\1 \2/p' \
  >   log/access.log | sort -u
  /hello.txt HTTP/1.1 200 6
  /hello.txt HTTP/2.0 200 6
  /hello.txt HTTP/2.0 200 8
  /none HTTP/2.0 404 16
