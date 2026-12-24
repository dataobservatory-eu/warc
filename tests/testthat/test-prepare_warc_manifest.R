test_that("minimal manifests receive optional record fields", {
  resources <- data.frame(
    file = "example.csv",
    target_uri = "https://example.org/data.csv",
    media_type = "text/csv"
  )

  manifest <- prepare_warc_manifest(resources)

  expect_identical(manifest$record_type, "resource")
  expect_identical(manifest$record_id, NA_character_)
  expect_identical(manifest$refers_to, NA_character_)
  expect_identical(manifest$file, resources$file)
})

test_that("invalid manifest structures are rejected", {
  expect_error(prepare_warc_manifest(data.frame()))
  expect_error(prepare_warc_manifest("example.csv"))

  resources <- data.frame(
    file = "example.csv",
    target_uri = "https://example.org/data.csv",
    media_type = "text/csv",
    record_type = "response"
  )

  expect_error(
    prepare_warc_manifest(resources),
    "Unsupported manifest record type"
  )
})


# Required manifest columns -----------------------------------------------

test_that("required manifest columns contain non-empty character values", {
  resources <- data.frame(
    file = "example.csv",
    target_uri = "https://example.org/data.csv",
    media_type = "text/csv"
  )

  for (field in names(resources)) {
    for (value in list(NA_character_, "", "   ", 123)) {
      invalid <- resources
      invalid[[field]] <- value

      expect_error(
        prepare_warc_manifest(invalid),
        paste0("Invalid manifest column: ", field)
      )
    }
  }
})


test_that("missing and duplicated manifest columns are rejected", {
  resources <- data.frame(
    file = "example.csv",
    target_uri = "https://example.org/data.csv",
    media_type = "text/csv"
  )

  for (field in names(resources)) {
    invalid <- resources
    invalid[[field]] <- NULL

    expect_error(
      prepare_warc_manifest(invalid),
      "Invalid WARC resource manifest"
    )
  }

  names(resources)[2L] <- "file"

  expect_error(
    prepare_warc_manifest(resources),
    "Invalid WARC resource manifest"
  )
})


# Optional record fields --------------------------------------------------

test_that("optional record identifiers must be character vectors", {
  resources <- data.frame(
    file = "example.csv",
    target_uri = "https://example.org/data.csv",
    media_type = "text/csv"
  )

  for (field in c("record_id", "refers_to")) {
    for (value in list(123, TRUE, NA)) {
      invalid <- resources
      invalid[[field]] <- value

      expect_error(
        prepare_warc_manifest(invalid),
        paste0("Invalid manifest column: ", field)
      )
    }
  }
})


# Manifest preservation ---------------------------------------------------

test_that("prepared manifests preserve supplied values and row order", {
  resources <- data.frame(
    file = c("data.csv", "description.nt"),
    target_uri = rep("urn:example:resource", 2L),
    media_type = c("text/csv", "application/n-triples"),
    record_type = c("resource", "metadata"),
    record_id = c(
      "urn:example:resource-record",
      "urn:example:metadata-record"
    ),
    refers_to = c(
      NA_character_,
      "urn:example:resource-record"
    ),
    curator_note = c("Original resource", "Description")
  )

  manifest <- prepare_warc_manifest(resources)

  expect_identical(manifest, resources)
})


test_that("manifest preparation does not assign record identifiers", {
  resources <- data.frame(
    file = c("a.txt", "b.txt"),
    target_uri = c("urn:example:a", "urn:example:b"),
    media_type = rep("text/plain", 2L),
    record_id = c("urn:example:record-a", NA_character_)
  )

  manifest <- prepare_warc_manifest(resources)

  expect_identical(manifest$record_id, resources$record_id)
  expect_identical(manifest$record_type, rep("resource", 2L))
  expect_identical(manifest$refers_to, rep(NA_character_, 2L))
})
