test_that("a bundled WACZ archive is recognised", {
  out <- detect_archive_format(
    warc_example("delini-minimal.wacz")
  )

  expect_s3_class(out, "data.frame")
  expect_named(out, c("filename", "format", "valid"))
  expect_identical(out$format, "wacz")
  expect_true(out$valid)
})

test_that("multiple files are detected independently", {
  file <- warc_example("delini-minimal.wacz")
  missing <- tempfile()

  out <- detect_archive_format(c(file, missing, file))

  expect_equal(nrow(out), 3L)
  expect_identical(out$format, c("wacz", NA_character_, "wacz"))
  expect_identical(out$valid, c(TRUE, FALSE, TRUE))
  expect_identical(out$filename, basename(c(file, missing, file)))
})

test_that("both uncompressed WARC versions are recognised", {
  file <- withr::local_tempfile()

  for (version in c("WARC/1.0", "WARC/1.1")) {
    writeBin(charToRaw(paste0(version, "\r\n")), file)

    out <- detect_archive_format(file)

    expect_identical(out$format, "warc")
    expect_true(out$valid)
  }
})

test_that("compressed WARC archives are recognised", {
  destination <- withr::local_tempdir()

  extract_wacz(
    warc_example("delini-minimal.wacz"),
    destination = destination
  )

  out <- detect_archive_format(
    file.path(destination, "archive", "data.warc.gz")
  )

  expect_identical(out$format, "warc.gz")
  expect_true(out$valid)
})

test_that("unsupported files are reported as invalid", {
  file <- withr::local_tempfile()
  writeLines("Ordinary text", file)

  out <- detect_archive_format(file)

  expect_identical(out$format, NA_character_)
  expect_false(out$valid)
})

test_that("empty input preserves the return schema", {
  out <- detect_archive_format(character())

  expect_equal(dim(out), c(0L, 3L))
  expect_type(out$filename, "character")
  expect_type(out$format, "character")
  expect_type(out$valid, "logical")
})

test_that("non-character input is rejected", {
  expect_error(detect_archive_format(1), "character vector")
})
