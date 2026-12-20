test_that("HTTP payload reading preserves original bytes", {
  payload <- as.raw(c(0, 255, 13, 10, 13, 10, 128))

  headers <- c(
    "HTTP/1.1 200 OK",
    "Content-Type: application/octet-stream",
    paste0("Content-Length: ", length(payload)),
    "Set-Cookie: first=1",
    "Set-Cookie: second=2"
  )

  header_bytes <- charToRaw(
    paste0(paste(headers, collapse = "\r\n"), "\r\n\r\n")
  )

  block <- c(header_bytes, payload)
  response <- read_http_payload(block)

  expect_identical(response$status_line, "HTTP/1.1 200 OK")
  expect_identical(response$header_bytes, header_bytes)
  expect_identical(response$payload, payload)

  # Preserve repeated HTTP header fields.

  expect_identical(
    unname(response$headers[names(response$headers) == "Set-Cookie"]),
    c("first=1", "second=2")
  )

  # Preserve responses without a payload.

  empty <- read_http_payload(
    charToRaw("HTTP/1.1 204 No Content\r\n\r\n")
  )

  expect_identical(empty$payload, raw())

  # Reject incomplete or malformed HTTP responses.

  expect_error(
    read_http_payload(charToRaw("HTTP/1.1 200 OK")),
    "Missing HTTP header terminator"
  )

  expect_error(
    read_http_payload(charToRaw("Invalid response\r\n\r\n")),
    "Invalid HTTP response status line"
  )
})
