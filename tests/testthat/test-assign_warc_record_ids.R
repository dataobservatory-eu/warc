test_that("existing identifiers are preserved and missing ones assigned", {
  existing <- "urn:uuid:00000000-0000-4000-8000-000000000001"

  manifest <- data.frame(
    record_id = c(existing, NA_character_, NA_character_)
  )

  result <- assign_warc_record_ids(manifest)

  expect_identical(result$record_id[1], existing)
  expect_true(all(grepl(
    "^urn:uuid:", result$record_id
  )))
  expect_false(anyNA(result$record_id))
  expect_equal(length(unique(result$record_id)), 3L)
})

test_that("duplicate and invalid identifiers are rejected", {
  expect_error(
    assign_warc_record_ids(data.frame(
      record_id = c("urn:example:1", "urn:example:1")
    )),
    "Duplicate WARC record identifiers"
  )

  expect_error(
    assign_warc_record_ids(data.frame(
      record_id = "invalid"
    )),
    "Invalid WARC record identifier"
  )
})

test_that("fully identified manifests remain unchanged", {
  manifest <- data.frame(
    record_id = c("urn:example:1", "urn:example:2")
  )

  expect_identical(
    assign_warc_record_ids(manifest),
    manifest
  )
})
