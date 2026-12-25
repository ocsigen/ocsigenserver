The count of connections per client address (see ../per-address/test.ml): an
IPv6 address counts for its /64 network, and an IPv4-mapped one for its IPv4
address.

  $ ../per-address/test.exe
  acquire 192.0.2.1: true
  acquire 192.0.2.1: true
  acquire 192.0.2.1: false
  acquire 192.0.2.2: true
  acquire 192.0.2.1: true
  acquire ::ffff:192.0.2.2: true
  acquire ::ffff:192.0.2.2: false
  acquire 2001:db8:1:2::1: true
  acquire 2001:db8:1:2:ffff::7: true
  acquire 2001:db8:1:2:abcd::1: false
  acquire 2001:db8:1:3::1: true
  count 2001:db8:1:2::42: 2
  count 192.0.2.1 after its releases: 0
  no limit: true
