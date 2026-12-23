test_that("common record headers are constructed correctly", {
  block <- charToRaw("abc")
  record_id <- "urn:uuid:00000000-0000-4000-8000-000000000001"
  record_date <- as.POSIXct(
    "2026-12-23 12:00:00",
    tz = "UTC"
  )

  for (type in c("warcinfo", "resource", "metadata")) {
    headers <- create_record_headers(
      block, type, record_id, record_date
    )

    expect_identical(headers[["WARC-Type"]], type)
    expect_identical(
      headers[["WARC-Record-ID"]],
      paste0("<", record_id, ">")
    )
    expect_identical(
      headers[["WARC-Date"]],
      "2026-12-23T12:00:00Z"
    )
    expect_true(verify_warc_digest(
      block, headers[["WARC-Block-Digest"]]
    )$valid)
  }

  expect_error(create_record_headers(
    block, "response", record_id, record_date
  ), "Unsupported record type")
})
