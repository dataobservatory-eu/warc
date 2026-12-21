test_that("read_wacz_index reads an authentic CDXJ index", {
  file <- warc_example("delini-minimal.wacz")
  hash <- digest::digest(file, algo = "sha256", file = TRUE)

  index <- read_wacz_index(file)

  expect_s3_class(index, "data.frame")
  expect_equal(dim(index), c(10L, 10L))

  expect_named(index, c(
    "urlkey", "timestamp", "url", "digest", "mime",
    "offset", "length", "recordDigest", "status", "filename"
  ))

  expect_type(index$timestamp, "character")
  expect_true(all(nchar(index$timestamp) == 17L))
  expect_true(all(index$offset >= 0))
  expect_true(all(index$length > 0))
  expect_true(all(index$filename == "data.warc.gz"))

  expect_equal(sum(index$status == 200L), 9L)
  expect_equal(sum(index$status == 404L), 1L)

  expect_identical(
    digest::digest(file, algo = "sha256", file = TRUE),
    hash
  )
})


test_that("read_wacz_index preserves repeated captures", {
  index <- read_wacz_index(
    warc_example("delini-minimal.wacz")
  )

  css <- index[grepl("/style.css$", index$url), ]

  expect_equal(nrow(css), 2L)
  expect_identical(css$url[1L], css$url[2L])
  expect_identical(css$digest[1L], css$digest[2L])

  expect_false(identical(css$timestamp[1L], css$timestamp[2L]))
  expect_false(identical(css$recordDigest[1L], css$recordDigest[2L]))
  expect_false(identical(css$offset[1L], css$offset[2L]))

  expect_identical(css$mime, c("text/css", "warc/revisit"))
})


test_that("read_wacz_index supports an empty index", {
  fixture <- create_wacz_fixture()

  withr::defer(unlink(fixture))

  index <- read_wacz_index(fixture)

  expect_s3_class(index, "data.frame")
  expect_equal(nrow(index), 0L)
  expect_named(index, c("urlkey", "timestamp"))
})
