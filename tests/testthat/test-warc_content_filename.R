test_that("WARC content filenames preserve meaningful URI filenames", {
  expect_identical(
    warc_content_filename(
      "https://example.org/images/farmhouse.jpg",
      "image/jpeg"
    ),
    "farmhouse.jpg"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/assets/styles.css?v=1#section",
      "text/css"
    ),
    "styles.css"
  )
})

test_that("WARC content filenames derive missing extensions", {
  expect_identical(
    warc_content_filename(
      "https://example.org/",
      "text/html; charset=UTF-8"
    ),
    "index.html"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/collection",
      "text/html"
    ),
    "collection.html"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/image",
      "IMAGE/PNG"
    ),
    "image.png"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/",
      "application/octet-stream"
    ),
    "index.bin"
  )
})

test_that("WARC content filenames tolerate missing metadata", {
  expect_identical(
    warc_content_filename(NA_character_, "image/jpeg"),
    "index.jpg"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/resource",
      NA_character_
    ),
    "resource.bin"
  )

  expect_identical(
    warc_content_filename(NA_character_, NA_character_),
    "index.bin"
  )
})

test_that("WARC content filenames respect filesystem restrictions", {
  expect_identical(
    warc_content_filename(
      "https://example.org/CON.txt",
      "text/plain"
    ),
    "_CON.txt"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/aux",
      "text/plain"
    ),
    "_aux.txt"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/my document.pdf",
      "application/pdf"
    ),
    "my_document.pdf"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/../../document.pdf",
      "application/pdf"
    ),
    "document.pdf"
  )

  expect_identical(
    warc_content_filename(
      "https://example.org/..",
      "text/html"
    ),
    "index.html"
  )

  filename <- warc_content_filename(
    paste0("https://example.org/", strrep("a", 300)),
    "text/html"
  )

  expect_lte(nchar(filename), 185L)
  expect_true(endsWith(filename, ".html"))
})
