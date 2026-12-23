test_that("resource headers preserve identity and fixity", {
  block <- charToRaw("abc")

  headers <- create_resource_headers(
    block = block,
    target_uri = "https://example.org/resource",
    media_type = "text/plain",
    record_id = "urn:uuid:00000000-0000-4000-8000-000000000001",
    record_date = as.POSIXct(
      "2026-12-23 12:00:00",
      tz = "UTC"
    )
  )

  checksum <- paste0(
    "sha256:",
    "ba7816bf8f01cfea414140de5dae2223",
    "b00361a396177a9cb410ff61f20015ad"
  )

  expect_identical(headers[["WARC-Type"]], "resource")
  expect_identical(
    headers[["WARC-Target-URI"]],
    "https://example.org/resource"
  )
  expect_identical(
    headers[["WARC-Date"]],
    "2026-12-23T12:00:00Z"
  )
  expect_identical(headers[["WARC-Block-Digest"]], checksum)
  expect_identical(headers[["WARC-Payload-Digest"]], checksum)
  expect_false("Content-Length" %in% names(headers))
})
