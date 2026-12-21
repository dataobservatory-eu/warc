test_that("warc_payload_bytes preserves directly archived resources", {
  block <- as.raw(c(0, 255, 13, 10, 128))
  headers <- c("WARC-Type" = "resource")

  expect_identical(warc_payload_bytes(headers, block), block)
})


test_that("warc_payload_bytes separates HTTP response payloads", {
  payload <- as.raw(c(0, 255, 13, 10, 128))

  block <- c(
    charToRaw(paste0(
      "HTTP/1.1 200 OK\r\n",
      "Content-Type: application/octet-stream\r\n",
      "Content-Length: 5\r\n\r\n"
    )),
    payload
  )

  headers <- c(
    "WARC-Type" = "response",
    "Content-Type" = "application/http; msgtype=response"
  )

  expect_identical(warc_payload_bytes(headers, block), payload)
})


test_that("warc_payload_bytes distinguishes empty payloads", {
  headers <- c(
    "WARC-Type" = "response",
    "Content-Type" = "application/http; msgtype=response"
  )

  block <- charToRaw(
    "HTTP/1.1 204 No Content\r\nContent-Length: 0\r\n\r\n"
  )

  expect_identical(warc_payload_bytes(headers, block), raw())
  expect_identical(
    warc_payload_bytes(c("WARC-Type" = "resource"), raw()),
    raw()
  )
})


test_that("warc_payload_bytes defers unsupported record types", {
  block <- charToRaw("Example content")

  types <- c(
    "request", "revisit", "conversion",
    "continuation", "metadata", "warcinfo"
  )

  for (type in types) {
    headers <- c("WARC-Type" = type)

    expect_null(warc_payload_bytes(headers, block))
  }

  expect_null(warc_payload_bytes(character(), block))
})


test_that("warc_payload_bytes defers segmented and truncated records", {
  block <- charToRaw("Example content")

  fields <- c(
    "WARC-Segment-Number",
    "WARC-Segment-Origin-ID",
    "WARC-Segment-Total-Length",
    "WARC-Truncated"
  )

  for (field in fields) {
    headers <- c(
      "WARC-Type" = "resource",
      setNames("1", field)
    )

    expect_null(warc_payload_bytes(headers, block))
  }
})


test_that("warc_payload_bytes defers encoded HTTP responses", {
  headers <- c(
    "WARC-Type" = "response",
    "Content-Type" = "application/http; msgtype=response"
  )

  encodings <- c(
    "Transfer-Encoding: chunked",
    "Content-Encoding: gzip"
  )

  for (encoding in encodings) {
    block <- charToRaw(paste0(
      "HTTP/1.1 200 OK\r\n",
      encoding, "\r\n\r\n",
      "Example content"
    ))

    expect_null(warc_payload_bytes(headers, block))
  }
})


test_that("warc_payload_bytes defers non-HTTP responses", {
  headers <- c(
    "WARC-Type" = "response",
    "Content-Type" = "application/octet-stream"
  )

  expect_null(
    warc_payload_bytes(headers, charToRaw("Example content"))
  )
})


test_that("warc_payload_bytes recognises case-insensitive header names", {
  headers <- c("warc-type" = "resource")
  block <- charToRaw("Example content")

  expect_identical(warc_payload_bytes(headers, block), block)
})
