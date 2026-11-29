An error of the system while the configuration is applied, here a module
whose initialization cannot open a file, stops the server with the message
of the system and exit code 9.

  $ cat > main.conf <<CONF
  > <ocsigen><server>
  > <port>0</port>
  > <extension name="unreadable"/>
  > </server></ocsigen>
  > CONF
  $ ../config-system-error/test.exe main.conf >out.log 2>&1; echo "exit $?"
  exit 9
  $ grep -o 'Fatal - .*' out.log
  Fatal - missing.txt: No such file or directory

It does so too in a file of an <extconf> directory, which is not left out:

  $ mkdir conf.d
  $ echo '<ocsigen><server><extension name="unreadable"/></server></ocsigen>' \
  >   > conf.d/unreadable.conf
  $ cat > extconf.conf <<CONF
  > <ocsigen><server>
  > <port>0</port>
  > <extconf dir="conf.d"/>
  > </server></ocsigen>
  > CONF
  $ ../config-system-error/test.exe extconf.conf >out.log 2>&1; echo "exit $?"
  exit 9
  $ grep -o 'Fatal - .*' out.log
  Fatal - missing.txt: No such file or directory
