test_that("warcinfo headers describe archive information", {
  block <- create_warcinfo_block(c(
    software = "warc 0.1.2",
    format = "WARC File Format 1.1"
  ))

  headers <- create_warcinfo_headers(
    block = block,
    record_id = "urn:uuid:00000000-0000-4000-8000-000000000001",
    record_date = as.POSIXct(
      "2026-12-23 12:00:00",
      tz = "UTC"
    )
  )

  expect_identical(headers[["WARC-Type"]], "warcinfo")
  expect_identical(
    headers[["Content-Type"]],
    "application/warc-fields"
  )
  expect_identical(
    headers[["WARC-Date"]],
    "2026-12-23T12:00:00Z"
  )
  expect_true(verify_warc_digest(
    block, headers[["WARC-Block-Digest"]]
  )$valid)

  expect_false("WARC-Target-URI" %in% names(headers))
  expect_false("WARC-Payload-Digest" %in% names(headers))
  expect_false("Content-Length" %in% names(headers))
})
