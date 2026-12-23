test_that("valid extraction parameters are accepted", {
  file <- warc_example("delini-minimal.wacz")
  destination <- tempfile()

  expect_null(validate_extract_content_parameters(
    file, destination, NULL, NULL
  ))

  expect_null(validate_extract_content_parameters(
    file, destination, c("files", "views"),
    "archive/data.warc.gz"
  ))
})

test_that("invalid archive files are rejected", {
  destination <- tempfile()

  for (file in list(NULL, NA_character_, "", 1, c("a", "b"))) {
    expect_error(
      validate_extract_content_parameters(
        file, destination, NULL, NULL
      ),
      "file must be"
    )
  }

  expect_error(
    validate_extract_content_parameters(
      tempfile(), destination, NULL, NULL
    ),
    "Archive file does not exist"
  )

  empty <- withr::local_tempfile()
  file.create(empty)

  expect_error(
    validate_extract_content_parameters(
      empty, destination, NULL, NULL
    ),
    "Archive file is empty"
  )
})

test_that("invalid destinations are rejected", {
  file <- warc_example("delini-minimal.wacz")

  for (destination in list(NULL, NA_character_, "", 1)) {
    expect_error(
      validate_extract_content_parameters(
        file, destination, NULL, NULL
      ),
      "destination must be"
    )
  }

  expect_error(
    validate_extract_content_parameters(file, file, NULL, NULL),
    "destination must be a directory"
  )
})

test_that("invalid content categories are rejected", {
  file <- warc_example("delini-minimal.wacz")

  for (content in list("unknown", character(), NA_character_, 1)) {
    expect_error(
      validate_extract_content_parameters(
        file, tempfile(), content, NULL
      ),
      "content must be"
    )
  }
})

test_that("invalid archive selectors are rejected", {
  file <- warc_example("delini-minimal.wacz")

  for (archive in list("", NA_character_, 1, c("a", "b"))) {
    expect_error(
      validate_extract_content_parameters(
        file, tempfile(), NULL, archive
      ),
      "archive must be"
    )
  }
})
