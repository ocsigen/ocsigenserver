When Revproxy gets no response from its target, the client gets a 502, and a
warning in the log says why, without the path and query of the request.
Nothing listens on port 1 of the target. Self-contained POSIX sh.

  $ . ../server-test-helpers.sh
  $ free_ports 3
  $ ocsigenserver --reverse-proxy http://127.0.0.1:1 --port $PORT1 \
  >   >proxy.log 2>&1 &
  $ PROXY_PID=$!
  $ trap 'kill $PROXY_PID $RAW $CONF_PID 2>/dev/null' EXIT
  $ wait_server $PROXY_PID proxy.log http://127.0.0.1:$PORT1/
  $ curl -s -o /dev/null -w '%{http_code}\n' \
  >   "http://127.0.0.1:$PORT1/a?token=x"
  502

The request of wait_server logged the same line, hence sort -u:

  $ grep -o 'Cannot get a response.*' proxy.log | sort -u
  Cannot get a response from http://127.0.0.1:1: Unix.Unix_error(Unix.ECONNREFUSED, "connect", "")

The raw target (../revproxy-forwarding/raw.ml) listens on PORT2, and a proxy
to it on PORT3, which accepts two connections at a time (its listening socket
counts as one), with a timeout of one second:

  $ ../revproxy-forwarding/raw.exe $PORT2 >raw.log 2>&1 &
  $ RAW=$!
  $ wait_server $RAW raw.log http://127.0.0.1:$PORT2/length
  $ cat > proxy.conf <<EOF
  > <ocsigen><server>
  > <port>127.0.0.1:$PORT3</port>
  > <maxconnected>3</maxconnected>
  > <extension findlib-package="ocsigenserver.ext.revproxy"/>
  > <host>
  >   <revproxy suburl="(.*)" dest="http://127.0.0.1:$PORT2/\1"
  >     timeout="1"/>
  > </host>
  > </server></ocsigen>
  > EOF
  $ ocsigenserver -c proxy.conf >proxy-conf.log 2>&1 &
  $ CONF_PID=$!
  $ wait_server $CONF_PID proxy-conf.log http://127.0.0.1:$PORT3/length
  $ status () {
  >   curl -s -o /dev/null -w '%{http_code}\n' --max-time 2 \
  >     "http://127.0.0.1:$PORT3/$1"
  > }
  $ mask_port () { sed "s/127.0.0.1:$PORT2/127.0.0.1:TARGET_PORT/"; }

A target that resets the connection after reading the request, as a server
that crashes, gives a 502 too. The request ends, and frees its connection: the
proxy goes on answering, more requests than it accepts connections at a time.

  $ for _ in 1 2 3 4 5; do status reset; done
  502
  502
  502
  502
  502
  $ status length
  200
  $ grep -o 'Cannot get a response.*' proxy-conf.log | mask_port | sort -u
  Cannot get a response from http://127.0.0.1:TARGET_PORT: IO error: Unix.Unix_error(Unix.ECONNRESET, "read", "")

A target that accepts the request, but does not answer, gives a 504 Gateway
Timeout after the timeout, and the proxy closes its connection to it. Its
requests do not take the connections of the proxy either:

  $ for _ in 1 2 3; do status silent; done
  504
  504
  504
  $ status length
  200
  $ wait_log raw.log '/silent' 3
  $ grep '/silent' raw.log
  /silent: connection closed
  /silent: connection closed
  /silent: connection closed
  $ grep -o 'Timeout while.*' proxy-conf.log | mask_port
  Timeout while waiting for http://127.0.0.1:TARGET_PORT
  Timeout while waiting for http://127.0.0.1:TARGET_PORT
  Timeout while waiting for http://127.0.0.1:TARGET_PORT

A target that stops reading the body of the request gives a 504 too, once the
proxy has written what the buffers of the system take, and the timeout has
passed without progress. The proxy closes its connection to the target, which
sees it when it reads again, here at the next connection:

  $ head -c 6000000 /dev/zero >big
  $ curl -s -o /dev/null -w '%{http_code}\n' --max-time 10 -H 'Expect:' \
  >   --data-binary @big http://127.0.0.1:$PORT3/stalled
  504
  $ status length
  200
  $ grep '/stalled' raw.log
  /stalled: connection closed

The timeout bounds each write to the target, not the whole upload: a body
that the target reads as it comes may take longer, here about 3 seconds.

  $ head -c 300000 /dev/zero >slow
  $ curl -s --max-time 20 -H 'Expect:' --limit-rate 100k \
  >   --data-binary @slow http://127.0.0.1:$PORT3/upload
  received 300000 bytes
