The configuration file that the installation copies to ocsigenserver.conf
is well formed, and gives <logdir> only as a comment, so that a fresh
install logs to the standard output and error.

  $ ../sample-config/test.exe ../../ocsigenserver.conf.sample
  no <logdir>
  $ grep -c '^ *<!-- <logdir>.*</logdir> -->$' ../../ocsigenserver.conf.sample
  1
