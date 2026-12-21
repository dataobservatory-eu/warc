test_that("verify_warc verifies an authentic WARC archive", {
  destination <- extract_wacz(
    warc_example("delini-minimal.wacz")
  )

  withr::defer(unlink(destination, recursive = TRUE))

  file <- file.path(destination, "archive", "data.warc.gz")
  hash <- digest::digest(file, algo = "sha256", file = TRUE)

  result <- verify_warc(file)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 17L)
  expect_identical(result$position, seq_len(17L))

  expect_equal(sum(result$block_valid, na.rm = TRUE), 16L)
  expect_equal(sum(is.na(result$block_valid)), 1L)

  expect_equal(sum(result$payload_valid, na.rm = TRUE), 9L)
  expect_equal(sum(is.na(result$payload_valid)), 8L)

  expect_false(any(!result$block_valid, na.rm = TRUE))
  expect_false(any(!result$payload_valid, na.rm = TRUE))

  supported <- result$record_type %in% c("response", "resource")

  expect_true(all(result$payload_valid[supported]))
  expect_true(all(is.na(result$payload_valid[!supported])))

  expect_identical(
    digest::digest(file, algo = "sha256", file = TRUE),
    hash
  )
})
