test_that("WARC content block reading preserves original bytes", {
  payload <- as.raw(c(0, 255, 13, 10, 13, 10, 128))
  record <- create_warc_record(payload)

  con <- rawConnection(c(record, record), open = "rb")
  withr::defer(close(con))

  header <- read_warc_header(con)
  block <- read_warc_block(con, header$content_length)

  expect_identical(block, payload)

  # Confirm that the connection is positioned at the next record.

  next_header <- read_warc_header(con)

  expect_identical(next_header, header)

  expect_identical(
    read_warc_block(con, next_header$content_length),
    payload
  )

  expect_null(read_warc_header(con))

  # Reject truncated content blocks.

  truncated <- rawConnection(payload, open = "rb")
  withr::defer(close(truncated))

  expect_error(
    read_warc_block(truncated, length(payload) + 1L),
    "Truncated WARC content block"
  )

  # Reject missing record terminators.

  incomplete <- rawConnection(payload, open = "rb")
  withr::defer(close(incomplete))

  expect_error(
    read_warc_block(incomplete, length(payload)),
    "Invalid WARC record terminator"
  )
})
