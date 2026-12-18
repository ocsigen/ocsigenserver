--version prints the version written in options.ml by configure, "dev" in a
plain dune build:

  $ options=../../src/files/ocsigenserver.conf/options.ml
  $ built=$(sed -n 's/^let version = "\(.*\)"$/\1/p' $options)
  $ test "$(ocsigenserver --version)" = "$built" || ocsigenserver --version
  $ test -n "$built"

configure writes the contents of the VERSION file into options.ml. It runs in
a copy of the files it needs, so as to leave the source tree alone, and with a
stub ocamlfind, so that its checks of the libraries pass whatever ocamlfind
would find:

  $ mkdir -p conf/src/files/ocsigenserver.conf stub
  $ cp ../../configure ../../VERSION conf/
  $ printf '#!/bin/sh\nexit 0\n' >stub/ocamlfind
  $ chmod +x stub/ocamlfind
  $ PATH="$PWD/stub:$PATH" sh conf/configure >conf/configure.log 2>&1 \
  >   || cat conf/configure.log
  $ version=$(head -n 1 ../../VERSION)
  $ generated=conf/src/files/ocsigenserver.conf/options.ml
  $ grep -Fx "let version = \"$version\"" $generated >/dev/null \
  >   || grep "^let version" $generated

VERSION must match the version in dune-project:

  $ grep -Fx "(version $version)" ../../dune-project >/dev/null \
  >   || echo "VERSION: $version"
