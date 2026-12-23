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
