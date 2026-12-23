test_that("declared WARC constituents are listed", {
  file <- warc_example("delini-minimal.wacz")
  out <- list_archives(file)

  expect_s3_class(out, "data.frame")
  expect_named(out, c("archive", "size", "size_label"))
  expect_equal(nrow(out), 1L)

  expect_identical(out$archive, "archive/data.warc.gz")
  expect_equal(out$size, 245274)
  expect_identical(out$size_label, "239.53 KiB")
})

test_that("listing does not modify the source archive", {
  file <- warc_example("delini-minimal.wacz")
  hash <- digest::digest(file, algo = "sha256", file = TRUE)

  list_archives(file)

  expect_identical(
    digest::digest(file, algo = "sha256", file = TRUE),
    hash
  )
})

test_that("missing resource declarations are rejected", {
  file <- create_wacz_fixture()
  on.exit(unlink(file), add = TRUE)

  expect_error(
    list_archives(file),
    "Missing or invalid WACZ resource declarations"
  )
})


test_that("standalone WARC archives are rejected", {
  file <- withr::local_tempfile(fileext = ".warc")

  writeBin(
    create_warc_record(charToRaw("Example content")),
    file
  )

  expect_error(
    list_archives(file),
    "requires a valid WACZ package"
  )
})

test_that("unsupported and missing files are rejected", {
  file <- withr::local_tempfile()
  writeLines("Ordinary text", file)

  expect_error(
    list_archives(file),
    "requires a valid WACZ package"
  )

  expect_error(
    list_archives(tempfile()),
    "requires a valid WACZ package"
  )
})

test_that("only a single input file is accepted", {
  file <- warc_example("delini-minimal.wacz")

  for (input in list(NULL, "", NA_character_, 1, c(file, file))) {
    expect_error(
      list_archives(input),
      "file must be a non-empty character scalar"
    )
  }
})


test_that("standalone WARC archives return a single row", {
  file <- withr::local_tempfile(fileext = ".warc")
  writeBin(
    create_warc_record(charToRaw("Example content")),
    file
  )

  expect_message(
    out <- list_archives(file),
    "Standalone WARC archive"
  )

  expect_s3_class(out, "data.frame")
  expect_named(out, c("archive", "size", "size_label"))
  expect_equal(nrow(out), 1L)
  expect_identical(out$archive, basename(file))
  expect_equal(out$size, file.size(file))
  expect_identical(out$size_label, format_bytes(file.size(file)))
})

test_that("compressed standalone WARC archives return a single row", {
  file <- withr::local_tempfile(fileext = ".warc.gz")

  con <- gzfile(file, open = "wb")
  writeBin(
    create_warc_record(charToRaw("Example content")),
    con
  )
  close(con)

  expect_message(
    out <- list_archives(file),
    "Standalone WARC archive"
  )

  expect_s3_class(out, "data.frame")
  expect_named(out, c("archive", "size", "size_label"))
  expect_equal(nrow(out), 1L)
  expect_identical(out$archive, basename(file))
  expect_equal(out$size, file.size(file))
  expect_identical(out$size_label, format_bytes(file.size(file)))
})

test_that("unsupported and missing files are rejected", {
  file <- withr::local_tempfile()
  writeLines("Ordinary text", file)

  expect_error(
    list_archives(file),
    "Not a recognised, structurally readable web archive"
  )

  expect_error(
    list_archives(tempfile()),
    "Not a recognised, structurally readable web archive"
  )
})
