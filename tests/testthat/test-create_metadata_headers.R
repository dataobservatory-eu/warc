test_that("metadata headers preserve documentary associations", {
  block <- charToRaw("Example metadata")

  headers <- create_metadata_headers(
    block = block,
    target_uri = "https://example.org/resource",
    media_type = "text/plain",
    record_id = "urn:uuid:00000000-0000-4000-8000-000000000002",
    record_date = as.POSIXct(
      "2026-12-23 12:00:00",
      tz = "UTC"
    ),
    refers_to = "urn:uuid:00000000-0000-4000-8000-000000000001"
  )

  expect_identical(headers[["WARC-Type"]], "metadata")

  expect_identical(
    headers[["WARC-Refers-To"]],
    "<urn:uuid:00000000-0000-4000-8000-000000000001>"
  )

  expect_identical(
    headers[["WARC-Target-URI"]],
    "https://example.org/resource"
  )

  expect_true(verify_warc_digest(
    block, headers[["WARC-Block-Digest"]]
  )$valid)

  expect_false("WARC-Payload-Digest" %in% names(headers))
})
