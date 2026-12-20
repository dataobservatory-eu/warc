test_that("WARC observation preserves headers and binary record boundaries", {
  # Include null bytes, non-text bytes and CRLF sequences in the
  # content block. None of these may be interpreted as headers
  # or record boundaries.

  payload <- as.raw(c(0, 255, 13, 10, 13, 10, 128, 65))

  first <- create_warc_record(payload, version = "1.0")

  second <- create_warc_record(
    charToRaw("Second resource"),
    version = "1.1",
    record_id = "urn:uuid:00000000-0000-4000-8000-000000000002"
  )

  # Represent the same record sequence in two physical forms:
  # an uncompressed file and a concatenation of gzip members.

  plain <- tempfile(fileext = ".warc")
  compressed <- tempfile(fileext = ".warc.gz")

  withr::defer(unlink(c(plain, compressed)))

  writeBin(c(first, second), plain)

  # Write the first record as an independent gzip member.
  con <- gzfile(compressed, open = "wb")
  writeBin(first, con)
  close(con)

  # Append the second record as another gzip member.
  # This reproduces the concatenated gzip member structure
  # commonly used in compressed WARC archives.
  con <- gzfile(compressed, open = "ab")
  writeBin(second, con)
  close(con)

  # Observe both instantiations independently.

  observed_plain <- observe_warc(plain)
  observed_compressed <- observe_warc(compressed)

  expect_false(observed_plain$compressed)
  expect_true(observed_compressed$compressed)

  expect_equal(observed_plain$bytes, file.size(plain))
  expect_equal(observed_compressed$bytes, file.size(compressed))

  # Compression changes the material representation but must
  # not change the observed documentary header declarations.

  expect_length(observed_plain$records, 2L)
  expect_length(observed_compressed$records, 2L)

  expect_identical(
    observed_plain$records,
    observed_compressed$records
  )

  # Preserve the WARC version and existing record identifiers.

  records <- observed_plain$records

  expect_identical(records[[1]]$version, "WARC/1.0")
  expect_identical(records[[2]]$version, "WARC/1.1")

  expect_identical(
    records[[1]]$headers[["WARC-Record-ID"]],
    "<urn:uuid:00000000-0000-4000-8000-000000000001>"
  )

  expect_identical(
    records[[2]]$headers[["WARC-Record-ID"]],
    "<urn:uuid:00000000-0000-4000-8000-000000000002>"
  )

  expect_identical(
    records[[1]]$headers[["Content-Length"]],
    as.character(length(payload))
  )

  # Observation must reject incomplete materialisations rather
  # than silently treating truncated records as complete.

  truncated <- tempfile(fileext = ".warc")
  withr::defer(unlink(truncated))

  writeBin(head(first, -2L), truncated)

  expect_error(
    observe_warc(truncated),
    "Invalid WARC record terminator"
  )
})


create_content_record <- function(
  block,
  record_type,
  target_uri,
  media_type,
  id = 1L
) {
  headers <- c(
    "WARC/1.1",
    paste0("WARC-Type: ", record_type),
    sprintf(
      "WARC-Record-ID: <urn:uuid:00000000-0000-4000-8000-%012d>",
      id
    ),
    "WARC-Date: 2026-12-20T12:00:00Z",
    paste0("WARC-Target-URI: ", target_uri),
    paste0("Content-Type: ", media_type),
    paste0("Content-Length: ", length(block))
  )

  c(
    charToRaw(paste0(paste(headers, collapse = "\r\n"), "\r\n\r\n")),
    block,
    as.raw(c(13, 10, 13, 10))
  )
}
