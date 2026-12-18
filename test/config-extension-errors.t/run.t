An element or an attribute that an extension rejects in the configuration
file stops the server at start-up, with a message that says which one.

  $ mkdir -p log
  $ cat > attr.conf <<CONF
  > <ocsigen><server>
  > <port>0</port>
  > <logdir>log</logdir>
  > <extension findlib-package="ocsigenserver.ext.cors"/>
  > <host hostfilter="*"><cors foo="1"/></host>
  > </server></ocsigen>
  > CONF
  $ ocsigenserver -c attr.conf >out.log 2>&1; echo "exit $?"
  exit 50
  $ grep -o 'Fatal - .*' out.log
  Fatal - Error in configuration file: Unexpected attribute foo in tag cors

  $ cat > missing.conf <<CONF
  > <ocsigen><server>
  > <port>0</port>
  > <logdir>log</logdir>
  > <extension findlib-package="ocsigenserver.ext.deflatemod"/>
  > <host hostfilter="*"><deflate/></host>
  > </server></ocsigen>
  > CONF
  $ ocsigenserver -c missing.conf >out.log 2>&1; echo "exit $?"
  exit 50
  $ grep -o 'Fatal - .*' out.log
  Fatal - Error in configuration file: Obligatory attribute compress not in tag deflate

A wrong value of an attribute of <cors> is reported with what is expected:

  $ cat > cors.conf <<CONF
  > <ocsigen><server>
  > <port>0</port>
  > <logdir>log</logdir>
  > <extension findlib-package="ocsigenserver.ext.cors"/>
  > <host hostfilter="*"><cors credentials="yes"/></host>
  > </server></ocsigen>
  > CONF
  $ ocsigenserver -c cors.conf >out.log 2>&1; echo "exit $?"
  exit 50
  $ grep -o 'Fatal - .*' out.log
  Fatal - Error in configuration file: The credentials attribute of <cors> must be true or false, not "yes"
  $ sed 's/credentials="yes"/max_age="-1"/' cors.conf > cors2.conf
  $ ocsigenserver -c cors2.conf >out.log 2>&1; echo "exit $?"
  exit 50
  $ grep -o 'Fatal - .*' out.log
  Fatal - Error in configuration file: The max_age attribute of <cors> must be a non-negative number of seconds, not "-1"
  $ sed 's/credentials="yes"/max_age="one day"/' cors.conf > cors3.conf
  $ ocsigenserver -c cors3.conf >out.log 2>&1; echo "exit $?"
  exit 50
  $ grep -o 'Fatal - .*' out.log
  Fatal - Error in configuration file: The max_age attribute of <cors> must be a non-negative number of seconds, not "one day"
  $ sed 's/credentials="yes"/max_age="0x3c"/' cors.conf > cors4.conf
  $ ocsigenserver -c cors4.conf >out.log 2>&1; echo "exit $?"
  exit 50
  $ grep -o 'Fatal - .*' out.log
  Fatal - Error in configuration file: The max_age attribute of <cors> must be a non-negative number of seconds, not "0x3c"

An invalid regular expression is reported with the element and attribute
that hold it:

  $ bad_regexp () {
  >   printf '%s' '<ocsigen><server><port>0</port><logdir>log</logdir>' \
  >     "<extension findlib-package=\"ocsigenserver.ext.$1\"/>" \
  >     "<host hostfilter=\"*\">$2</host></server></ocsigen>" > regexp.conf
  >   ocsigenserver -c regexp.conf >out.log 2>&1; echo "exit $?"
  >   grep -o 'Fatal - .*' out.log
  > }
  $ bad_regexp accesscontrol \
  >   '<if><header name="origin" regexp="a(b"/><then><forbidden/></then></if>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <header regexp>
  $ bad_regexp accesscontrol \
  >   '<if><path regexp="a(b"/><then><forbidden/></then></if>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <path regexp>
  $ bad_regexp accesscontrol '<ifnotfound code="a(b"><forbidden/></ifnotfound>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <ifnotfound code>
  $ bad_regexp rewritemod '<rewrite regexp="a(b" url="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <rewrite regexp>
  $ bad_regexp redirectmod '<redirect suburl="a(b" dest="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <redirect suburl>
  $ bad_regexp redirectmod '<redirect fullurl="a(b" dest="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <redirect fullurl>
  $ bad_regexp revproxy '<revproxy suburl="a(b" dest="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <revproxy suburl>
  $ bad_regexp revproxy '<revproxy fullurl="a(b" dest="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <revproxy fullurl>
  $ bad_regexp staticmod '<static regexp="a(b" dest="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <static regexp>
  $ bad_regexp staticmod '<static code="a(b" dest="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <static code>
  $ bad_regexp userconf \
  >   '<userconf regexp="a(b" conf="c" url="u" prefix="p" localpath="l"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <userconf regexp>
  $ bad_regexp outputfilter \
  >   '<outputfilter header="location" regexp="a(b" dest="x"/>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <outputfilter regexp>
  $ bad_regexp extendconfiguration \
  >   '<charset><regexp regexp="a(b" value="utf-8"/></charset>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <regexp> of <charset>
  $ bad_regexp extendconfiguration \
  >   '<contenttype><regexp regexp="a(b" value="text/plain"/></contenttype>'
  exit 50
  Fatal - Error in configuration file: Bad regular expression "a(b" in <regexp> of <contenttype>
