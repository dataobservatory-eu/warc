test_that("read_wacz_pages reads an authentic page inventory", {
  file <- warc_example("delini-minimal.wacz")
  hash <- digest::digest(file, algo = "sha256", file = TRUE)

  result <- read_wacz_pages(file)

  expect_named(result, c("metadata", "pages"))
  expect_identical(result$metadata$format, "json-pages-1.0")
  expect_s3_class(result$pages, "data.frame")

  expect_true(all(c("id", "url", "ts") %in% names(result$pages)))

  expect_true(any(grepl("index.html$", result$pages$url)))
  expect_true(any(grepl("about.html$", result$pages$url)))

  expect_identical(
    digest::digest(file, algo = "sha256", file = TRUE),
    hash
  )
})


test_that("read_wacz_pages preserves repeated page observations", {
  fixture <- create_wacz_pages_fixture(c(
    '{"format":"json-pages-1.0","id":"pages"}',
    '{"id":"1","url":"https://example.org/","title":"Example"}',
    '{"id":"2","url":"https://example.org/"}'
  ))

  withr::defer(unlink(fixture))

  result <- read_wacz_pages(fixture)

  expect_equal(nrow(result$pages), 2L)
  expect_identical(result$pages$id, c("1", "2"))
  expect_identical(
    result$pages$url,
    rep("https://example.org/", 2)
  )
  expect_identical(
    result$pages$title,
    c("Example", NA_character_)
  )
})


test_that("read_wacz_pages supports an inventory without pages", {
  fixture <- create_wacz_pages_fixture(
    '{"format":"json-pages-1.0","id":"pages"}'
  )

  withr::defer(unlink(fixture))

  result <- read_wacz_pages(fixture)

  expect_identical(result$metadata$format, "json-pages-1.0")
  expect_s3_class(result$pages, "data.frame")
  expect_equal(nrow(result$pages), 0L)
})


test_that("read_wacz_pages rejects a missing inventory", {
  fixture <- create_wacz_pages_fixture()

  withr::defer(unlink(fixture))

  expect_error(
    read_wacz_pages(fixture),
    "Missing WACZ page inventory"
  )
})


test_that("read_wacz_pages rejects an empty inventory", {
  fixture <- create_wacz_pages_fixture(character(0))

  withr::defer(unlink(fixture))

  expect_error(
    read_wacz_pages(fixture),
    "WACZ page inventory is empty"
  )
})


test_that("read_wacz_pages rejects malformed JSONL", {
  fixture <- create_wacz_pages_fixture(c(
    '{"format":"json-pages-1.0","id":"pages"}',
    '{"id":'
  ))

  withr::defer(unlink(fixture))

  expect_error(read_wacz_pages(fixture))
})
