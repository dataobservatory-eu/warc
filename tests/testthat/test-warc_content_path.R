test_that("WARC content paths preserve website hierarchy", {
  expect_identical(
    warc_content_path(
      "https://example.org/collections/delini/",
      "text/html"
    ),
    "content/example.org/collections/delini/index.html"
  )

  expect_identical(
    warc_content_path(
      "https://example.org/collections/delini/assets/reprex.svg",
      "image/svg+xml"
    ),
    "content/example.org/collections/delini/assets/reprex.svg"
  )

  expect_identical(
    warc_content_path(
      "https://example.org/",
      "text/html"
    ),
    "content/example.org/index.html"
  )
})

test_that("WARC content paths exclude queries and fragments", {
  expect_identical(
    warc_content_path(
      "https://example.org/fonts/bootstrap-icons.woff?v=1",
      "font/woff"
    ),
    "content/example.org/fonts/bootstrap-icons.woff"
  )

  expect_identical(
    warc_content_path(
      "https://example.org/collection/#description",
      "text/html"
    ),
    "content/example.org/collection/index.html"
  )
})

test_that("Supplementary visual representations are arranged separately", {
  expect_identical(
    warc_content_path(
      "urn:thumbnail:https://example.org/collection/",
      "image/png"
    ),
    "thumbnails/example.org/collection/index.png"
  )

  expect_identical(
    warc_content_path(
      "urn:thumbnail:https://example.org/changelog.html",
      "image/png"
    ),
    "thumbnails/example.org/changelog.png"
  )

  expect_identical(
    warc_content_path(
      "urn:view:https://example.org/legal.html",
      "image/png"
    ),
    "views/example.org/legal.png"
  )
})

test_that("Unsuccessful HTTP responses are arranged separately", {
  expect_identical(
    warc_content_path(
      "https://example.org/assets/reprex.svg",
      "text/html",
      "HTTP/1.1 404 Not Found"
    ),
    "errors/example.org/assets/reprex.svg"
  )

  expect_identical(
    warc_content_path(
      "https://example.org/index.html",
      "text/html",
      "HTTP/1.1 200 OK"
    ),
    "content/example.org/index.html"
  )
})

test_that("WARC content paths tolerate missing target URIs", {
  expect_identical(
    warc_content_path(NA_character_, "image/png"),
    "other/index.png"
  )

  expect_identical(
    warc_content_path(NA_character_, NA_character_),
    "other/index.bin"
  )
})

test_that("WARC content paths respect filesystem restrictions", {
  expect_error(
    warc_content_path(
      "https://example.org/../../document.pdf",
      "application/pdf"
    ),
    "Unsafe target URI path"
  )

  expect_error(
    warc_content_path(
      "https://example.org/./document.pdf",
      "application/pdf"
    ),
    "Unsafe target URI path"
  )

  expect_identical(
    warc_content_path(
      "https://example.org/CON/document.pdf",
      "application/pdf"
    ),
    "content/example.org/_CON/document.pdf"
  )

  expect_identical(
    warc_content_path(
      "https://example.org/my documents/report.pdf",
      "application/pdf"
    ),
    "content/example.org/my_documents/report.pdf"
  )
})
