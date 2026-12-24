test_that("known extensions return expected media types", {
  expect_equal(
    guess_media_type(c("data.csv", "photo.jpg", "document.pdf")),
    c("text/csv", "image/jpeg", "application/pdf")
  )
})

test_that("extension matching is case-insensitive", {
  expect_equal(
    guess_media_type(c("photo.JPG", "photo.jpg")),
    rep("image/jpeg", 2)
  )
})

test_that("unknown and absent extensions use generic fallback", {
  expect_equal(
    guess_media_type(c("README", "file.xyz123", "")),
    rep("application/octet-stream", 3)
  )
})

test_that("curated preferences are respected", {
  expect_equal(
    guess_media_type(c("program.exe", "video.mkv", "file.art")),
    c(
      "application/vnd.microsoft.portable-executable",
      "video/matroska",
      "application/octet-stream"
    )
  )
})

test_that("missing and empty inputs are handled", {
  expect_identical(
    guess_media_type(NA_character_),
    NA_character_
  )

  expect_identical(
    guess_media_type(character()),
    character()
  )
})

test_that("invalid inputs are rejected", {
  expect_error(guess_media_type(123), "character vector")
})
