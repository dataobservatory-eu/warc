test_that("WARC header values are retrieved case-insensitively", {
  headers <- c(
    "WARC-Type" = "response",
    "WARC-Record-ID" = "<urn:uuid:00000000-0000-4000-8000-000000000001>",
    "Content-Type" = "application/http; msgtype=response"
  )

  expect_identical(
    warc_header_value(headers, "WARC-Type"),
    "response"
  )

  expect_identical(
    warc_header_value(headers, "warc-type"),
    "response"
  )

  expect_identical(
    warc_header_value(headers, "CONTENT-TYPE"),
    "application/http; msgtype=response"
  )

  expect_identical(
    warc_header_value(headers, "WARC-Record-ID"),
    "<urn:uuid:00000000-0000-4000-8000-000000000001>"
  )
})

test_that("Missing WARC header values remain missing", {
  headers <- c("WARC-Type" = "resource")

  expect_identical(
    warc_header_value(headers, "WARC-Payload-Digest"),
    NA_character_
  )

  expect_identical(
    warc_header_value(character(), "WARC-Type"),
    NA_character_
  )
})

test_that("Ambiguous WARC header values are not silently resolved", {
  headers <- c(
    "WARC-Type" = "response",
    "warc-type" = "resource"
  )

  expect_identical(
    warc_header_value(headers, "WARC-Type"),
    NA_character_
  )

  repeated <- c(
    "Content-Type" = "text/html",
    "Content-Type" = "text/html"
  )

  expect_identical(
    warc_header_value(repeated, "Content-Type"),
    NA_character_
  )
})

test_that("WARC header values are returned without modification", {
  headers <- c(
    "WARC-Target-URI" = "https://example.org/?a=1&b=2",
    "WARC-Profile" = "",
    "Content-Type" = "Text/HTML; Charset=UTF-8"
  )

  expect_identical(
    warc_header_value(headers, "WARC-Target-URI"),
    "https://example.org/?a=1&b=2"
  )

  expect_identical(
    warc_header_value(headers, "WARC-Profile"),
    ""
  )

  expect_identical(
    warc_header_value(headers, "Content-Type"),
    "Text/HTML; Charset=UTF-8"
  )
})
