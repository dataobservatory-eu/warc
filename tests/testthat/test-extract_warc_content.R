test_that("WARC content extraction preserves conflicting payloads", {
  root <- withr::local_tempdir()

  first <- create_content_record(
    charToRaw("First version"),
    "resource",
    "https://example.org/document.txt",
    "text/plain",
    id = 1L
  )

  second <- create_content_record(
    charToRaw("Second version"),
    "resource",
    "https://example.org/document.txt",
    "text/plain",
    id = 2L
  )

  file <- file.path(root, "collision.warc")
  writeBin(c(first, second), file)

  destination <- file.path(root, "recovered")
  resources <- extract_warc_content(file, destination)

  expect_equal(nrow(resources), 2L)
  expect_length(unique(resources$target_uri), 1L)
  expect_length(unique(resources$path), 2L)

  expect_identical(
    resources$relative_path,
    c(
      "content/example.org/document.txt",
      "content/example.org/document--record-2.txt"
    )
  )

  expect_identical(
    readLines(resources$path[1], warn = FALSE),
    "First version"
  )

  expect_identical(
    readLines(resources$path[2], warn = FALSE),
    "Second version"
  )
})


test_that("WARC content extraction preserves conflicting payloads", {
  root <- withr::local_tempdir()

  first <- create_content_record(
    charToRaw("First version"),
    "resource",
    "https://example.org/document.txt",
    "text/plain",
    id = 1L
  )

  second <- create_content_record(
    charToRaw("Second version"),
    "resource",
    "https://example.org/document.txt",
    "text/plain",
    id = 2L
  )

  file <- file.path(root, "collision.warc")
  writeBin(c(first, second), file)

  destination <- file.path(root, "recovered")
  resources <- extract_warc_content(file, destination)

  expect_equal(nrow(resources), 2L)
  expect_length(unique(resources$target_uri), 1L)
  expect_length(unique(resources$path), 2L)

  expect_identical(
    resources$relative_path,
    c(
      "content/example.org/document.txt",
      "content/example.org/document--record-2.txt"
    )
  )

  expect_identical(
    readLines(resources$path[1], warn = FALSE),
    "First version"
  )

  expect_identical(
    readLines(resources$path[2], warn = FALSE),
    "Second version"
  )
})
