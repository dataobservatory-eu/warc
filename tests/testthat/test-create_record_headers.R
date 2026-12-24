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


# Content block validation ------------------------------------------------

test_that("record headers require binary content", {
  expect_error(
    create_record_headers(
      block = "Not raw",
      record_type = "resource",
      record_id = "urn:example:record",
      record_date = Sys.time()
    ),
    "block must be a raw vector"
  )
})


# Record identifier validation --------------------------------------------

test_that("record identifiers must be absolute unbracketed URIs", {
  invalid_ids <- list(
    NULL,
    NA_character_,
    "",
    123,
    c("urn:example:one", "urn:example:two"),
    "relative/path",
    "<urn:example:record>",
    "urn:example:invalid record"
  )

  for (id in invalid_ids) {
    expect_error(
      create_record_headers(
        block = raw(),
        record_type = "resource",
        record_id = id,
        record_date = Sys.time()
      ),
      "Expected an absolute record URI"
    )
  }
})


# Record timestamp validation ---------------------------------------------

test_that("record creation times must be finite scalar POSIXct values", {
  invalid_dates <- list(
    NULL,
    "2026-12-24T12:00:00Z",
    as.Date("2026-12-24"),
    as.POSIXct(NA_character_, tz = "UTC"),
    as.POSIXct(Inf, origin = "1970-01-01", tz = "UTC"),
    rep(Sys.time(), 2L)
  )

  for (date in invalid_dates) {
    expect_error(
      create_record_headers(
        block = raw(),
        record_type = "resource",
        record_id = "urn:example:record",
        record_date = date
      ),
      "Invalid record creation time"
    )
  }
})


# Timestamp normalisation -------------------------------------------------

test_that("record creation times are serialised in UTC", {
  record_date <- as.POSIXct(
    "2026-12-24 13:00:00",
    tz = "Europe/Budapest"
  )

  headers <- create_record_headers(
    block = raw(),
    record_type = "resource",
    record_id = "urn:example:record",
    record_date = record_date
  )

  expect_identical(
    headers[["WARC-Date"]],
    "2026-12-24T12:00:00Z"
  )

  expect_true(
    verify_warc_digest(
      raw(),
      headers[["WARC-Block-Digest"]]
    )$valid
  )
})
