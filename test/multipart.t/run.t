The errors of a multipart body: the file being read is closed, whatever the
error. A malformed body (a part header that is not a header, no closing
boundary, lines ending in LF...) is a bad request, and the reason is logged.

  $ ../multipart/test.exe 2>&1
  "--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"f\"\r\n\r\nx\r\n--B--\r\n"
  0 parameters, 1 files, 1 created
  "--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"f\"\r\n\r\nabc\r\n--B--\r\n"
  0 parameters, 1 files, 1 created
  "--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"f\"\r\n\r\nabcd\r\n--B--\r\n"
  Too long, 1 created
  "--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"f\"\r\n\r\nx\r\n--B--\r\n"
  Ocsigen.Multipart.Ocsigen_upload_forbidden, 0 created
  A body whose reading fails, in a file:
  Read_failed, 1 created
  "--B\r\nfoo\r\n\r\nx\r\n--B--\r\n"
  test.exe: [INFO] Multipart body rejected: malformed multipart header line
  Bad request, 0 created
  "--B\r\n Content-Disposition: form-data\r\n\r\nx\r\n--B--\r\n"
  test.exe: [INFO] Multipart body rejected: missing name in Content-Disposition
  Bad request, 0 created
  "--B"
  test.exe: [INFO] Multipart body rejected: opening multipart boundary not found
  Bad request, 0 created
  "--Bx"
  test.exe: [INFO] Multipart body rejected: malformed opening multipart boundary
  Bad request, 0 created
  "no boundary\r\n"
  test.exe: [INFO] Multipart body rejected: opening multipart boundary not found
  Bad request, 0 created
  "--B\r\nContent-Disposition: form-data; name=\"f\"\r\n\r\nx"
  test.exe: [INFO] Multipart body rejected: closing multipart boundary not found
  Bad request, 0 created
  "--B\nContent-Disposition: form-data; name=\"f\"\n\nx\n--B--\n"
  test.exe: [INFO] Multipart body rejected: malformed opening multipart boundary
  Bad request, 0 created
  "x"
  test.exe: [INFO] Multipart body rejected: its boundary is not valid
  Bad request, 0 created
