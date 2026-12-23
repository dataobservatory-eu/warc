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
