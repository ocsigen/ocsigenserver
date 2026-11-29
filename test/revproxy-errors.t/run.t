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
counts as one):

  $ ../revproxy-forwarding/raw.exe $PORT2 >raw.log 2>&1 &
  $ RAW=$!
  $ wait_server $RAW raw.log http://127.0.0.1:$PORT2/length
  $ cat > proxy.conf <<EOF
  > <ocsigen><server>
  > <port>127.0.0.1:$PORT3</port>
  > <maxconnected>3</maxconnected>
  > <extension findlib-package="ocsigenserver.ext.revproxy"/>
  > <host>
  >   <revproxy suburl="(.*)" dest="http://127.0.0.1:$PORT2/\1"/>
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
