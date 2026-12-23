test_that("a local resource can be packaged and verified", {
  directory <- withr::local_tempdir()
  source <- file.path(directory, "example.txt")
  destination <- file.path(directory, "example.warc")

  writeBin(charToRaw("Example resource"), source)

  resources <- data.frame(
    file = source,
    target_uri = "urn:example:resource",
    media_type = "text/plain"
  )

  archive <- write_warc(
    file = destination,
    resources = resources
  )

  expect_true(file.exists(archive))

  observation <- observe_warc(archive)
  expect_length(observation$records, 2L)

  verification <- verify_warc(archive)
  expect_true(all(verification$block_valid))
  expect_true(verification$payload_valid[2])
})
