test_that("WARC header reading preserves original bytes", {
  payload <- as.raw(c(0, 255, 13, 10, 128))
  record <- create_warc_record(payload)

  con <- rawConnection(record, open = "rb")
  withr::defer(close(con))

  header <- read_warc_header(con)

  expect_identical(header$version, "WARC/1.1")
  expect_equal(header$content_length, length(payload))

  expect_identical(
    header$header_bytes,
    head(record, -(length(payload) + 4L))
  )

  # Confirm that the connection is positioned at the content block.

  expect_identical(
    readBin(con, "raw", n = length(payload)),
    payload
  )

  expect_identical(
    readBin(con, "raw", n = 4L),
    as.raw(c(13, 10, 13, 10))
  )

  expect_null(read_warc_header(con))
})
