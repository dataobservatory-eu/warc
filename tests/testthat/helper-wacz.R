# Create a minimal synthetic WACZ fixture for extraction tests.
# The fixture reproduces the package structure but does not claim
# compliance with the WARC or WACZ specifications.

create_wacz_fixture <- function() {
  root <- tempfile("wacz-fixture-")
  dir.create(root)

  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  dir.create(file.path(root, "archive"))
  dir.create(file.path(root, "indexes"))
  dir.create(file.path(root, "pages"))

  writeLines(
    '{"profile":"data-package","wacz_version":"1.1.1"}',
    file.path(root, "datapackage.json")
  )

  writeLines(
    "{}",
    file.path(root, "datapackage-digest.json")
  )

  # Synthetic compressed content, not a conformant WARC record.
  con <- gzfile(file.path(root, "archive", "data.warc.gz"), "wb")
  writeBin(charToRaw("Example WARC content"), con)
  close(con)

  file.create(file.path(root, "indexes", "index.cdx"))

  writeLines(
    '{"format":"json-pages-1.0","id":"pages"}',
    file.path(root, "pages", "pages.jsonl")
  )

  fixture <- tempfile(fileext = ".wacz")

  zip::zipr(
    zipfile = fixture,
    files = list.files(root, recursive = TRUE),
    root = root,
    mode = "mirror"
  )

  fixture
}


# Create a fixture with internally consistent fixity declarations.
# Optionally alter a resource after calculating its checksum to
# simulate archival corruption without damaging the ZIP container.

create_verifiable_wacz_fixture <- function(corrupt = FALSE) {
  original <- create_wacz_fixture()
  root <- tempfile("wacz-verifiable-")

  dir.create(root)

  on.exit(unlink(original), add = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  utils::unzip(original, exdir = root)

  # Calculate fixity declarations from the original resource bytes.

  paths <- c(
    "archive/data.warc.gz",
    "indexes/index.cdx",
    "pages/pages.jsonl"
  )

  files <- file.path(root, paths)

  hashes <- vapply(files, function(path) {
    paste0(
      "sha256:",
      digest::digest(path, algo = "sha256", file = TRUE)
    )
  }, FUN.VALUE = character(1), USE.NAMES = FALSE)

  resources <- data.frame(
    name = basename(paths),
    path = paths,
    hash = hashes,
    bytes = file.size(files)
  )

  # Serialise the manifest before calculating its own checksum.

  manifest <- list(
    profile = "data-package",
    wacz_version = "1.1.1",
    resources = resources
  )

  manifest_file <- file.path(root, "datapackage.json")

  jsonlite::write_json(
    manifest,
    manifest_file,
    auto_unbox = TRUE,
    pretty = TRUE
  )

  manifest_hash <- paste0(
    "sha256:",
    digest::digest(manifest_file, algo = "sha256", file = TRUE)
  )

  jsonlite::write_json(
    list(
      path = "datapackage.json",
      hash = manifest_hash
    ),
    file.path(root, "datapackage-digest.json"),
    auto_unbox = TRUE
  )

  # Introduce a discrepancy between declared and actual bytes.
  # The manifest remains unchanged and independently verifiable.

  if (corrupt) {
    writeLines(
      "Altered index content",
      file.path(root, "indexes", "index.cdx")
    )
  }

  fixture <- tempfile(fileext = ".wacz")

  zip::zipr(
    zipfile = fixture,
    files = list.files(root, recursive = TRUE),
    root = root,
    mode = "mirror"
  )

  fixture
}


# Construct a minimal WARC resource record with a binary content
# block. Calculate Content-Length from bytes, not characters.
# This fixture generator supports parser testing, not general
# WARC serialisation.

create_warc_record <- function(
  payload,
  version = "1.1",
  record_id = "urn:uuid:00000000-0000-4000-8000-000000000001"
) {
  headers <- c(
    paste0("WARC/", version),
    "WARC-Type: resource",
    paste0("WARC-Record-ID: <", record_id, ">"),
    "WARC-Date: 2026-12-20T12:00:00Z",
    "WARC-Target-URI: https://example.org/resource",
    "Content-Type: application/octet-stream",
    paste0("Content-Length: ", length(payload))
  )

  c(
    charToRaw(paste0(paste(headers, collapse = "\r\n"), "\r\n\r\n")),
    payload,
    as.raw(c(13, 10, 13, 10))
  )
}
