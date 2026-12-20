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
