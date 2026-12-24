test_that("WARC record serialisation preserves binary content", {
  payload <- as.raw(c(0, 13, 10, 128, 255))

  headers <- c(
    "WARC-Type" = "resource",
    "WARC-Record-ID" =
      "<urn:uuid:00000000-0000-4000-8000-000000000001>",
    "WARC-Date" = "2026-12-20T12:00:00Z",
    "WARC-Target-URI" = "https://example.org/resource",
    "Content-Type" = "application/octet-stream"
  )

  con <- rawConnection(raw(), "wb")
  bytes <- write_warc_record(con, headers, payload)
  observed <- rawConnectionValue(con)
  close(con)

  expect_identical(observed, create_warc_record(payload))
  expect_equal(bytes, length(observed))
})


# Input validation --------------------------------------------------------

test_that("record serialisation rejects non-binary content", {
  con <- rawConnection(raw(), "wb")
  on.exit(close(con))

  headers <- c("WARC-Type" = "resource")

  expect_error(
    write_warc_record(con, headers, "Not raw"),
    "block must be a raw vector"
  )

  expect_identical(rawConnectionValue(con), raw())
})


test_that("record serialisation rejects invalid header vectors", {
  con <- rawConnection(raw(), "wb")
  on.exit(close(con))

  invalid_headers <- list(
    123,
    "resource",
    c("WARC-Type" = NA_character_),
    setNames("resource", NA_character_),
    setNames("resource", "")
  )

  for (headers in invalid_headers) {
    expect_error(
      write_warc_record(con, headers, raw()),
      "Invalid WARC headers"
    )
  }

  expect_identical(rawConnectionValue(con), raw())
})


test_that("record serialisation rejects malformed header fields", {
  con <- rawConnection(raw(), "wb")
  on.exit(close(con))

  invalid_headers <- list(
    c("WARC Type" = "resource"),
    c("WARC:Type" = "resource"),
    c("WARC-Type" = "resource\rmetadata"),
    c("WARC-Type" = "resource\nmetadata"),
    c("WARC-Type" = "resource\r\nContent-Length: 0")
  )

  for (headers in invalid_headers) {
    expect_error(
      write_warc_record(con, headers, raw()),
      "Invalid WARC header fields"
    )
  }

  expect_identical(rawConnectionValue(con), raw())
})


# Content length integrity ------------------------------------------------

test_that("manually supplied content lengths are rejected", {
  con <- rawConnection(raw(), "wb")
  on.exit(close(con))

  for (field in c(
    "Content-Length",
    "content-length",
    "CONTENT-LENGTH"
  )) {
    headers <- c(
      "WARC-Type" = "resource",
      setNames("100", field)
    )

    expect_error(
      write_warc_record(con, headers, raw()),
      "Content-Length is calculated automatically"
    )
  }

  expect_identical(rawConnectionValue(con), raw())
})
