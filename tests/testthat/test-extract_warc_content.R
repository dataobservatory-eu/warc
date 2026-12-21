test_that("WARC content extraction preserves bytes and context", {
  root <- withr::local_tempdir()

  html <- charToRaw("<html><body>Example</body></html>")
  binary <- as.raw(c(0, 255, 13, 10, 128))

  http <- c(
    charToRaw(paste0(
      "HTTP/1.1 200 OK\r\n",
      "Content-Type: text/html\r\n",
      "Content-Length: ", length(html), "\r\n\r\n"
    )),
    html
  )

  response <- create_content_record(
    block = http,
    record_type = "response",
    target_uri = "https://example.org/collection/",
    media_type = "application/http; msgtype=response",
    id = 1L
  )

  resource <- create_content_record(
    block = binary,
    record_type = "resource",
    target_uri = "https://example.org/collection/assets/image.png",
    media_type = "image/png",
    id = 2L
  )

  metadata <- create_content_record(
    block = charToRaw("description: Example\r\n"),
    record_type = "metadata",
    target_uri = "https://example.org/collection/",
    media_type = "application/warc-fields",
    id = 3L
  )

  archive <- c(response, metadata, resource)

  file <- file.path(root, "example.warc")
  writeBin(archive, file)

  destination <- file.path(root, "recovered")

  resources <- extract_warc_content(file, destination)

  # Preserve the contextual arrangement.

  expect_s3_class(resources, "data.frame")
  expect_equal(nrow(resources), 2L)

  expect_identical(
    resources$relative_path,
    c(
      "content/example.org/collection/index.html",
      "content/example.org/collection/assets/image.png"
    )
  )

  # Preserve original record references.

  expect_identical(resources$position, c(1L, 3L))

  expect_identical(
    resources$record_type,
    c("response", "resource")
  )

  expect_identical(
    resources$record_id,
    c(
      "<urn:uuid:00000000-0000-4000-8000-000000000001>",
      "<urn:uuid:00000000-0000-4000-8000-000000000002>"
    )
  )

  expect_identical(
    resources$status_line,
    c("HTTP/1.1 200 OK", NA_character_)
  )

  # Preserve the original content bytes.

  expect_true(all(file.exists(resources$path)))

  expect_identical(
    readBin(resources$path[1], "raw", n = length(html)),
    html
  )

  expect_identical(
    readBin(resources$path[2], "raw", n = length(binary)),
    binary
  )

  expect_equal(file.size(resources$path), resources$bytes)

  # Confirm that the source archive remains unchanged.

  expect_identical(
    readBin(file, "raw", n = length(archive)),
    archive
  )

  # Prevent extraction into populated directories.

  expect_error(
    extract_warc_content(file, destination),
    "Extraction directory must be empty"
  )

  # Confirm equivalent extraction from a compressed archive.

  compressed <- file.path(root, "example.warc.gz")

  con <- gzfile(compressed, open = "wb")
  writeBin(archive, con)
  close(con)

  recovered <- extract_warc_content(
    compressed,
    file.path(root, "compressed")
  )

  expect_identical(
    recovered$relative_path,
    resources$relative_path
  )

  expect_identical(recovered$bytes, resources$bytes)

  expect_identical(
    readBin(recovered$path[2], "raw", n = length(binary)),
    binary
  )
})

test_that("WARC content extraction prevents path collisions", {
  root <- withr::local_tempdir()

  first <- create_content_record(
    charToRaw("First version"),
    "resource",
    "https://example.org/document.txt",
    "text/plain",
    id = 1L
  )

  second <- create_content_record(
    charToRaw("Second version"),
    "resource",
    "https://example.org/document.txt",
    "text/plain",
    id = 2L
  )

  file <- file.path(root, "collision.warc")
  writeBin(c(first, second), file)

  destination <- file.path(root, "recovered")

  expect_error(
    extract_warc_content(file, destination),
    "Extraction path collision"
  )

  recovered <- file.path(
    destination,
    "content/example.org/document.txt"
  )

  expect_identical(
    readLines(recovered, warn = FALSE),
    "First version"
  )
})

test_that("Repeated identical payloads share a materialised file", {
  root <- withr::local_tempdir()

  payload <- as.raw(c(0, 255, 13, 10, 128))
  target_uri <- "https://example.org/image.png"

  first <- create_content_record(
    payload, "resource", target_uri, "image/png",
    id = 1L
  )

  second <- create_content_record(
    payload, "resource", target_uri, "image/png",
    id = 2L
  )

  file <- file.path(root, "repeated.warc")
  writeBin(c(first, second), file)

  destination <- file.path(root, "recovered")
  resources <- extract_warc_content(file, destination)

  expect_equal(nrow(resources), 2L)
  expect_identical(resources$position, c(1L, 2L))
  expect_equal(length(unique(resources$record_id)), 2L)
  expect_equal(length(unique(resources$path)), 1L)
  expect_identical(resources$target_uri, rep(target_uri, 2L))
  expect_equal(resources$bytes, rep(length(payload), 2L))

  expect_length(
    list.files(destination, recursive = TRUE),
    1L
  )

  expect_identical(
    readBin(resources$path[1L], "raw", n = length(payload)),
    payload
  )
})


test_that("Identical payloads do not conceal URI path collisions", {
  root <- withr::local_tempdir()

  payload <- charToRaw("Example content")

  first <- create_content_record(
    payload, "resource",
    "https://example.org/document.txt?v=1",
    "text/plain",
    id = 1L
  )

  second <- create_content_record(
    payload, "resource",
    "https://example.org/document.txt?v=2",
    "text/plain",
    id = 2L
  )

  file <- file.path(root, "collision.warc")
  writeBin(c(first, second), file)

  expect_error(
    extract_warc_content(file, file.path(root, "recovered")),
    "Extraction path collision"
  )
})
