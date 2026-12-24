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
  storage_root = storage_root,
  rel_root = "delini-minimal"
)

manifest
str(manifest)
View(manifest)
