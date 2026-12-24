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



# Target URI validation ---------------------------------------------------

test_that("resource target identifiers must be absolute URIs", {
  invalid_uris <- list(
    NULL,
    NA_character_,
    "",
    123,
    c("urn:example:one", "urn:example:two"),
    "relative/path",
    "<urn:example:resource>",
    "https://example.org/invalid path"
  )

  for (uri in invalid_uris) {
    expect_error(
      create_resource_headers(
        block = raw(),
        target_uri = uri,
        media_type = "text/plain",
        record_id = "urn:example:record",
        record_date = Sys.time()
      ),
      "Expected an absolute target URI"
    )
  }
})


# Media type validation ---------------------------------------------------

test_that("invalid media type values are rejected", {
  invalid_types <- list(
    NULL,
    NA_character_,
    "",
    "   ",
    123,
    c("text/plain", "text/html"),
    "text/plain\r",
    "text/plain\n"
  )

  for (type in invalid_types) {
    expect_error(
      create_resource_headers(
        block = raw(),
        target_uri = "urn:example:resource",
        media_type = type,
        record_id = "urn:example:record",
        record_date = Sys.time()
      ),
      "Invalid media type"
    )
  }
})

test_that("media type parameters are preserved", {
  headers <- create_resource_headers(
    block = charToRaw("Example"),
    target_uri = "urn:example:resource",
    media_type = "text/plain; charset=UTF-8",
    record_id = "urn:example:record",
    record_date = Sys.time()
  )

  expect_identical(
    headers[["Content-Type"]],
    "text/plain; charset=UTF-8"
  )
})
