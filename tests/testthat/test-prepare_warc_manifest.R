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
