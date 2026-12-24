test_that("public package data can be loaded internally", {
  lookup <- load_package_data("media_type_lookup")

  expect_s3_class(lookup, "data.frame")
  expect_gt(nrow(lookup), 0L)
  expect_identical(lookup, warc::media_type_lookup)
})

test_that("loading package data does not modify the global environment", {
  before <- ls(envir = globalenv(), all.names = TRUE)

  lookup <- load_package_data("media_type_lookup")

  after <- ls(envir = globalenv(), all.names = TRUE)

  expect_identical(before, after)
})

test_that("unknown datasets produce an error", {
  expect_warning(
    expect_error(
      load_package_data("nonexistent_dataset"),
      "not found"
    ),
    "not found"
  )
})
