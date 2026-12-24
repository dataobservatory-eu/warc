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


# Optional documentary references -----------------------------------------

test_that("metadata records can omit an explicit record reference", {
  headers <- create_metadata_headers(
    block = charToRaw("Example metadata"),
    target_uri = "urn:example:collection",
    media_type = "application/n-triples",
    record_id = "urn:example:metadata",
    record_date = Sys.time()
  )

  expect_identical(headers[["WARC-Type"]], "metadata")

  expect_identical(
    headers[["WARC-Target-URI"]],
    "urn:example:collection"
  )

  expect_false("WARC-Refers-To" %in% names(headers))
  expect_false("WARC-Payload-Digest" %in% names(headers))
  expect_true("WARC-Block-Digest" %in% names(headers))
})


# Reference URI validation ------------------------------------------------

test_that("metadata record references must be absolute URIs", {
  invalid_references <- list(
    NA_character_,
    "",
    123,
    c("urn:example:one", "urn:example:two"),
    "relative/path",
    "<urn:example:record>",
    "urn:example:invalid record"
  )

  for (reference in invalid_references) {
    expect_error(
      create_metadata_headers(
        block = raw(),
        target_uri = "urn:example:resource",
        media_type = "application/n-triples",
        record_id = "urn:example:metadata",
        record_date = Sys.time(),
        refers_to = reference
      ),
      "Expected an absolute reference URI"
    )
  }
})
