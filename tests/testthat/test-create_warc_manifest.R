library(warc)
devtools::load_all()

source_dir <- system.file(
  "extdata", "delini-minimal",
  package = "warc",
  mustWork = TRUE
)

storage_root <- tempfile("warc-")
dir.create(storage_root)

file.copy(source_dir, storage_root, recursive = TRUE)

manifest <- create_warc_manifest(
  collection_root = system.file(
    "extdata", "delini-minimal",
    package = "warc",
    mustWork = TRUE
  ),
  prefix = "https://demo.reprex.nl/collections/delini-minimal/"
)

manifest

manifest
str(manifest)
View(manifest)
