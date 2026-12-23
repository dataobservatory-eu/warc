test_that("a bundled WACZ archive is inspected", {
  file <- warc_example("delini-minimal.wacz")
  out <- inspect_archive(file)

  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 1L)

  expect_named(
    out,
    c(
      "filename", "format", "valid",
      "size", "size_label", "archive_date"
    )
  )

  expect_identical(out$filename, basename(file))
  expect_identical(out$format, "wacz")
  expect_true(out$valid)
  expect_equal(out$size, file.size(file))
  expect_identical(out$size_label, "246.85 KiB")

  expect_s3_class(out$archive_date, "POSIXct")
  expect_equal(
    out$archive_date,
    as.POSIXct("2026-12-21 15:56:42.260", tz = "UTC")
  )
})

test_that("multiple files are inspected independently", {
  file <- warc_example("delini-minimal.wacz")
  missing <- tempfile()

  out <- inspect_archive(c(file, missing, file))

  expect_equal(nrow(out), 3L)
  expect_identical(out$filename, basename(c(file, missing, file)))
  expect_identical(out$format, c("wacz", NA_character_, "wacz"))
  expect_identical(out$valid, c(TRUE, FALSE, TRUE))
  expect_true(is.na(out$size[2]))
  expect_true(is.na(out$size_label[2]))
  expect_true(is.na(out$archive_date[2]))
})

test_that("both uncompressed WARC versions are recognised", {
  file <- withr::local_tempfile()

  for (version in c("1.0", "1.1")) {
    record <- create_warc_record(
      payload = charToRaw("Example content"),
      version = version
    )

    writeBin(record, file)

    out <- inspect_archive(file)

    expect_identical(out$format, "warc")
    expect_true(out$valid)
    expect_equal(out$size, file.size(file))
    expect_true(is.na(out$archive_date))
  }
})

test_that("compressed WARC archives are inspected", {
  destination <- withr::local_tempdir()

  extract_wacz(
    warc_example("delini-minimal.wacz"),
    destination = destination
  )

  file <- file.path(destination, "archive", "data.warc.gz")
  out <- inspect_archive(file)

  expect_identical(out$format, "warc.gz")
  expect_true(out$valid)
  expect_equal(out$size, file.size(file))
  expect_false(is.na(out$archive_date))
})

test_that("incomplete WARC headers are reported as invalid", {
  file <- withr::local_tempfile()
  writeBin(charToRaw("WARC/1.1\r\n"), file)

  out <- inspect_archive(file)

  expect_identical(out$format, "warc")
  expect_false(out$valid)
  expect_true(is.na(out$archive_date))
})

test_that("unsupported files are retained in the inventory", {
  file <- withr::local_tempfile()
  writeLines("Ordinary text", file)

  out <- inspect_archive(file)

  expect_identical(out$format, NA_character_)
  expect_false(out$valid)
  expect_equal(out$size, file.size(file))
  expect_true(is.na(out$archive_date))
})

test_that("directories are not recognised as web archives", {
  directory <- withr::local_tempdir()
  out <- inspect_archive(directory)

  expect_equal(nrow(out), 1L)
  expect_identical(out$format, NA_character_)
  expect_false(out$valid)
})

test_that("empty input preserves the return schema", {
  out <- inspect_archive(character())

  expect_equal(dim(out), c(0L, 6L))
  expect_type(out$filename, "character")
  expect_type(out$format, "character")
  expect_type(out$valid, "logical")
  expect_type(out$size, "double")
  expect_type(out$size_label, "character")
  expect_s3_class(out$archive_date, "POSIXct")
})

test_that("non-character input is rejected", {
  expect_error(inspect_archive(1), "character vector")
})
