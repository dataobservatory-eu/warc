test_that("internal and external metadata references are accepted", {
  manifest <- data.frame(
    record_type = c("resource", "metadata", "metadata"),
    record_id = c("urn:example:1", "urn:example:2", "urn:example:3"),
    refers_to = c(NA_character_, "urn:example:1", "urn:external:1")
  )

  expect_true(validate_warc_references(manifest))
})

test_that("invalid record references are rejected", {
  manifest <- data.frame(
    record_type = "metadata",
    record_id = "urn:example:1",
    refers_to = "invalid"
  )

  expect_error(
    validate_warc_references(manifest),
    "Invalid WARC record reference"
  )

  manifest$refers_to <- manifest$record_id

  expect_error(
    validate_warc_references(manifest),
    "must not refer to themselves"
  )

  manifest$record_type <- "resource"
  manifest$refers_to <- "urn:example:2"

  expect_error(
    validate_warc_references(manifest),
    "Only metadata records"
  )
})

test_that("absent references are accepted", {
  manifest <- data.frame(
    record_type = "resource",
    record_id = "urn:example:1",
    refers_to = NA_character_
  )

  expect_true(validate_warc_references(manifest))
})
