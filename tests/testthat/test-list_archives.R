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
