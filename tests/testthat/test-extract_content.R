## Dispatch tests -------------------------------------------

test_that("WACZ archives are dispatched correctly", {
  file <- warc_example("delini-minimal.wacz")

  expect_message(
    out <- extract_content(file),
    "WACZ archive: delini-minimal.wacz"
  )

  expect_identical(out, initialise_extract_content_return())
})

test_that("uncompressed WARC archives are dispatched correctly", {
  file <- withr::local_tempfile(fileext = ".warc")

  writeBin(
    create_warc_record(charToRaw("Example content")),
    file
  )

  expect_message(
    out <- extract_content(file),
    "WARC archive:"
  )

  expect_identical(out, initialise_extract_content_return())
})

test_that("compressed WARC archives are dispatched correctly", {
  destination <- withr::local_tempdir()

  extract_wacz(
    warc_example("delini-minimal.wacz"),
    destination = destination
  )

  file <- file.path(destination, "archive", "data.warc.gz")

  expect_message(
    out <- extract_content(file),
    "WARC archive: data.warc.gz"
  )

  expect_identical(out, initialise_extract_content_return())
})

test_that("unsupported files are rejected before extraction", {
  file <- withr::local_tempfile()
  destination <- tempfile()

  writeLines("Ordinary text", file)

  expect_error(
    extract_content(file, destination = destination),
    "Not a recognised, structurally readable web archive"
  )

  expect_false(dir.exists(destination))
})

test_that("dispatch does not materialise content yet", {
  file <- warc_example("delini-minimal.wacz")
  destination <- tempfile()

  suppressMessages(
    extract_content(file, destination = destination)
  )

  expect_false(dir.exists(destination))
})


test_that("extract_content recovers the minimal WACZ fixture", {
  result <- extract_content(
    file = warc_example("delini-minimal.wacz")
  )

  expect_equal(dim(result), c(9L, 15L))

  expect_equal(sum(result$category == "files"), 4L)
  expect_equal(sum(result$category == "thumbnails"), 2L)
  expect_equal(sum(result$category == "views"), 2L)
  expect_equal(sum(result$category == "errors"), 1L)

  expect_true(all(file.exists(result$full_path)))
  expect_equal(file.size(result$full_path), result$size)
})
