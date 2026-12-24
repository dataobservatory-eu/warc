test_that("manifest records preserve source bytes", {
  directory <- withr::local_tempdir()
  path <- file.path(directory, "resource.bin")
  payload <- as.raw(c(0, 13, 10, 128, 255))
  writeBin(payload, path)

  record <- data.frame(
    file = path,
    target_uri = "urn:example:resource",
    media_type = "application/octet-stream",
    record_type = "resource",
    record_id = "urn:example:record",
    refers_to = NA_character_
  )

  con <- rawConnection(raw(), "wb")

  write_warc_manifest_record(
    con = con,
    record = record,
    record_date = as.POSIXct(
      "2026-12-23 12:00:00",
      tz = "UTC"
    ),
    warcinfo_id = "urn:example:archive"
  )

  bytes <- rawConnectionValue(con)
  close(con)

  con <- rawConnection(bytes, "rb")
  header <- read_warc_header(con)
  block <- read_warc_block(con, header$content_length)
  close(con)

  expect_identical(block, payload)
  expect_identical(
    header$headers[["WARC-Warcinfo-ID"]],
    "<urn:example:archive>"
  )
  expect_true(verify_warc_digest(
    block, header$headers[["WARC-Block-Digest"]]
  )$valid)
})



# Metadata record serialisation -------------------------------------------

test_that("metadata records preserve content and explicit references", {
  directory <- withr::local_tempdir()
  path <- file.path(directory, "description.nt")

  payload <- charToRaw(
    '<urn:example:resource> <https://schema.org/name> "Example" .\n'
  )

  writeBin(payload, path)

  record <- data.frame(
    file = path,
    target_uri = "urn:example:resource",
    media_type = "application/n-triples",
    record_type = "metadata",
    record_id = "urn:example:metadata",
    refers_to = "urn:example:resource-record"
  )

  con <- rawConnection(raw(), "wb")

  write_warc_manifest_record(
    con = con,
    record = record,
    record_date = as.POSIXct(
      "2026-12-24 12:00:00",
      tz = "UTC"
    ),
    warcinfo_id = "urn:example:archive"
  )

  bytes <- rawConnectionValue(con)
  close(con)

  con <- rawConnection(bytes, "rb")
  header <- read_warc_header(con)
  block <- read_warc_block(con, header$content_length)
  close(con)

  expect_identical(block, payload)

  expect_identical(
    header$headers[["WARC-Type"]],
    "metadata"
  )

  expect_identical(
    header$headers[["WARC-Refers-To"]],
    "<urn:example:resource-record>"
  )

  expect_identical(
    header$headers[["WARC-Target-URI"]],
    record$target_uri
  )

  expect_identical(
    header$headers[["Content-Type"]],
    record$media_type
  )

  expect_identical(
    header$headers[["WARC-Warcinfo-ID"]],
    "<urn:example:archive>"
  )

  expect_false(
    "WARC-Payload-Digest" %in% names(header$headers)
  )

  expect_true(verify_warc_digest(
    block, header$headers[["WARC-Block-Digest"]]
  )$valid)
})


# Incomplete source reads -------------------------------------------------

test_that("incomplete source reads do not produce partial records", {
  directory <- withr::local_tempdir()
  path <- file.path(directory, "resource.bin")

  payload <- as.raw(c(0, 13, 10, 128, 255))
  writeBin(payload, path)

  record <- data.frame(
    file = path,
    target_uri = "urn:example:resource",
    media_type = "application/octet-stream",
    record_type = "resource",
    record_id = "urn:example:record",
    refers_to = NA_character_
  )

  testthat::local_mocked_bindings(
    readBin = function(con, what, n, ...) {
      expect_identical(what, "raw")
      payload[-length(payload)]
    },
    .package = "base"
  )

  con <- rawConnection(raw(), "wb")
  on.exit(close(con))

  expect_error(
    write_warc_manifest_record(
      con = con,
      record = record,
      record_date = Sys.time(),
      warcinfo_id = "urn:example:archive"
    ),
    "Incomplete source read"
  )

  expect_identical(rawConnectionValue(con), raw())
  expect_equal(file.size(path), length(payload))
})
