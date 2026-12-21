test_that("verify_warc_digest verifies SHA-256 digests", {
  bytes <- charToRaw("abc")

  declared <- paste0(
    "sha256:",
    "ba7816bf8f01cfea414140de5dae2223",
    "b00361a396177a9cb410ff61f20015ad"
  )

  result <- verify_warc_digest(bytes, declared)

  expect_true(result$valid)
  expect_identical(result$observed, declared)
})


test_that("verify_warc_digest verifies SHA-1 digests", {
  bytes <- charToRaw("abc")
  declared <- "sha1:a9993e364706816aba3e25717850c26c9cd0d89d"

  result <- verify_warc_digest(bytes, declared)

  expect_true(result$valid)
  expect_identical(result$observed, declared)
})


test_that("verify_warc_digest normalises digest declarations", {
  bytes <- charToRaw("abc")

  declared <- paste0(
    "SHA-256:",
    "BA7816BF8F01CFEA414140DE5DAE2223",
    "B00361A396177A9CB410FF61F20015AD"
  )

  expect_true(verify_warc_digest(bytes, declared)$valid)
})


test_that("verify_warc_digest detects modified content", {
  declared <- "sha1:a9993e364706816aba3e25717850c26c9cd0d89d"

  result <- verify_warc_digest(charToRaw("abcd"), declared)

  expect_false(result$valid)
  expect_false(identical(result$observed, declared))
})


test_that("verify_warc_digest supports empty and binary payloads", {
  empty_digest <- paste0(
    "sha256:",
    "e3b0c44298fc1c149afbf4c8996fb924",
    "27ae41e4649b934ca495991b7852b855"
  )

  expect_true(verify_warc_digest(raw(), empty_digest)$valid)

  bytes <- as.raw(c(0, 255, 13, 10, 128))

  declared <- paste0(
    "sha256:",
    digest::digest(bytes, algo = "sha256", serialize = FALSE)
  )

  expect_true(verify_warc_digest(bytes, declared)$valid)
})


test_that("verify_warc_digest handles unavailable declarations", {
  bytes <- charToRaw("abc")

  declarations <- c(
    NA_character_,
    "",
    "invalid",
    "sha256:invalid",
    "sha512:1234",
    "sha1:VGMT4NSHA2AWVOR6EVYXQUGCNSONBWE5"
  )

  for (declared in declarations) {
    result <- verify_warc_digest(bytes, declared)

    expect_identical(result$valid, NA)
    expect_identical(result$observed, NA_character_)
  }
})
