# Basic archive writing ---------------------------------------------------

test_that("local resources are packaged without modifying their bytes", {
  root <- withr::local_tempdir()
  source <- file.path(root, "example.txt")
  destination <- file.path(root, "example.warc")
  payload <- charToRaw("Example resource")

  writeBin(payload, source)

  resources <- data.frame(
    file = source,
    target_uri = "urn:example:resource",
    media_type = "text/plain"
  )

  archive <- write_warc(destination, resources)

  expect_true(file.exists(archive))
  expect_identical(
    archive,
    normalizePath(destination, winslash = "/")
  )

  observation <- observe_warc(archive)

  expect_length(observation$records, 2L)
  expect_identical(
    vapply(
      observation$records,
      function(x) warc_header_value(x$headers, "WARC-Type"),
      character(1)
    ),
    c("warcinfo", "resource")
  )

  verification <- verify_warc(archive)

  expect_true(all(verification$block_valid))
  expect_true(verification$payload_valid[2L])

  recovered <- extract_warc_content(archive)

  expect_equal(nrow(recovered), 1L)
  expect_identical(recovered$target_uri, resources$target_uri)
  expect_identical(
    readBin(recovered$path, "raw", n = file.size(recovered$path)),
    payload
  )

  expect_identical(
    readBin(source, "raw", n = file.size(source)),
    payload
  )

  unlink(dirname(recovered$path), recursive = TRUE)
})


# Reviewed collection manifests -------------------------------------------

test_that("reviewed collection manifests support complete round trips", {
  root <- withr::local_tempdir()
  collection <- file.path(root, "collection")
  dir.create(collection)

  file.copy(
    list.files(
      warc_example("delini-minimal"),
      full.names = TRUE
    ),
    collection,
    recursive = TRUE
  )

  manifest <- create_warc_manifest(
    collection_root = collection,
    prefix = "https://example.org/collection/"
  )

  archive <- write_warc(
    file.path(root, "collection.warc"),
    resources = manifest
  )

  observation <- observe_warc(archive)
  verification <- verify_warc(archive)

  expect_length(observation$records, nrow(manifest) + 1L)
  expect_true(all(verification$block_valid))
  expect_true(all(verification$payload_valid[-1L]))

  recovered <- extract_warc_content(
    archive,
    destination = file.path(root, "recovered")
  )

  expect_equal(nrow(recovered), nrow(manifest))
  expect_setequal(recovered$target_uri, manifest$identifier)

  for (i in seq_len(nrow(manifest))) {
    original <- file.path(collection, manifest$rel_path[i])
    extracted <- recovered$path[
      recovered$target_uri == manifest$identifier[i]
    ]

    expect_identical(
      digest::digest(original, algo = "sha256", file = TRUE),
      digest::digest(extracted, algo = "sha256", file = TRUE)
    )
  }
})


# Information package assembly --------------------------------------------

test_that("assembly metadata is packaged and provenance is finalised", {
  root <- withr::local_tempdir()
  collection <- file.path(root, "collection")
  dir.create(collection)

  writeLines("Example resource", file.path(collection, "example.txt"))

  identifier <- "https://example.org/collection"

  manifest <- create_warc_manifest(
    collection_root = collection,
    prefix = paste0(identifier, "/")
  )

  create_inventory(
    manifest,
    identifier = identifier,
    title = "Example collection",
    curator = "Example Archive",
    held_by = "Example Archive"
  )

  assembly <- file.path(collection, "warc_metadata_assembly")
  provenance_file <- file.path(assembly, "provenance.nt")

  original_provenance <- readLines(provenance_file)
  original_inventory <- readLines(file.path(assembly, "inventory.nt"))
  original_description <- readLines(file.path(assembly, "description.nt"))

  archive <- write_warc(
    file.path(root, "collection.warc"),
    resources = manifest,
    identifier = identifier
  )

  observation <- observe_warc(archive)
  verification <- verify_warc(archive)

  types <- vapply(
    observation$records,
    function(x) warc_header_value(x$headers, "WARC-Type"),
    character(1)
  )

  expect_identical(
    types,
    c("warcinfo", "resource", rep("metadata", 3L))
  )

  expect_true(all(verification$block_valid))
  expect_true(verification$payload_valid[2L])

  metadata <- observation$records[types == "metadata"]

  expect_true(all(vapply(
    metadata,
    function(x) {
      warc_header_value(x$headers, "WARC-Target-URI") == identifier
    },
    logical(1)
  )))

  expect_true(all(vapply(
    metadata,
    function(x) {
      warc_header_value(x$headers, "Content-Type") ==
        "application/n-triples"
    },
    logical(1)
  )))

  final_provenance <- readLines(provenance_file)

  expect_length(final_provenance, length(original_provenance) + 1L)

  expect_identical(
    final_provenance[seq_along(original_provenance)],
    original_provenance
  )

  expect_match(
    tail(final_provenance, 1L),
    "http://www.w3.org/ns/prov#endedAtTime",
    fixed = TRUE
  )

  expect_identical(
    readLines(file.path(assembly, "inventory.nt")),
    original_inventory
  )

  expect_identical(
    readLines(file.path(assembly, "description.nt")),
    original_description
  )

  # Verify the embedded metadata bytes and their ordering.
  con <- file(archive, open = "rb")

  blocks <- lapply(observation$records, function(record) {
    header <- read_warc_header(con)
    read_warc_block(con, header$content_length)
  })

  close(con)

  metadata_files <- file.path(
    assembly,
    c("inventory.nt", "description.nt", "provenance.nt")
  )

  for (i in seq_along(metadata_files)) {
    expected <- readBin(
      metadata_files[i],
      "raw",
      n = file.size(metadata_files[i])
    )

    expect_identical(blocks[[i + 2L]], expected)
  }
})


# Technical record identification -----------------------------------------

test_that("supplied record identifiers and timestamps are preserved", {
  root <- withr::local_tempdir()
  source <- file.path(root, "example.txt")
  writeLines("Example", source)

  resources <- data.frame(
    file = source,
    target_uri = "urn:example:resource",
    media_type = "text/plain",
    record_id = "urn:example:record"
  )

  archive <- write_warc(
    file.path(root, "example.warc"),
    resources,
    warcinfo_id = "urn:example:warcinfo",
    record_date = as.POSIXct("2026-12-24 10:00:00", tz = "UTC")
  )

  records <- observe_warc(archive)$records

  expect_identical(
    warc_header_value(records[[1L]]$headers, "WARC-Record-ID"),
    "<urn:example:warcinfo>"
  )

  expect_identical(
    warc_header_value(records[[2L]]$headers, "WARC-Record-ID"),
    "<urn:example:record>"
  )

  expect_identical(
    warc_header_value(records[[2L]]$headers, "WARC-Warcinfo-ID"),
    "<urn:example:warcinfo>"
  )

  expect_true(all(vapply(
    records,
    function(x) {
      warc_header_value(x$headers, "WARC-Date") ==
        "2026-12-24T10:00:00Z"
    },
    logical(1)
  )))
})


# Empty resources ---------------------------------------------------------

test_that("empty resources are preserved as zero-length payloads", {
  root <- withr::local_tempdir()
  source <- file.path(root, "empty.txt")
  file.create(source)

  resources <- data.frame(
    file = source,
    target_uri = "urn:example:empty",
    media_type = "text/plain"
  )

  archive <- write_warc(
    file.path(root, "empty.warc"),
    resources
  )

  verification <- verify_warc(archive)

  expect_true(all(verification$block_valid))
  expect_true(verification$payload_valid[2L])

  recovered <- extract_warc_content(
    archive,
    destination = file.path(root, "recovered")
  )

  expect_equal(nrow(recovered), 1L)
  expect_equal(recovered$bytes, 0)
  expect_equal(file.size(recovered$path), 0)
})


# Destination protection --------------------------------------------------

test_that("existing destination files are not overwritten", {
  root <- withr::local_tempdir()
  source <- file.path(root, "example.txt")
  destination <- file.path(root, "existing.warc")

  writeLines("Example", source)
  writeLines("Existing archive", destination)

  resources <- data.frame(
    file = source,
    target_uri = "urn:example:resource",
    media_type = "text/plain"
  )

  expect_error(
    write_warc(destination, resources),
    "Destination already exists"
  )

  expect_identical(readLines(destination), "Existing archive")
})


# Failed assembly and provenance integrity ---------------------------------

test_that("failed packaging does not finalise the original assembly", {
  root <- withr::local_tempdir()
  collection <- file.path(root, "collection")
  dir.create(collection)

  writeLines("Example", file.path(collection, "example.txt"))

  identifier <- "https://example.org/collection"
  manifest <- create_warc_manifest(collection, uuid = TRUE)

  create_inventory(manifest, identifier = identifier)

  provenance_file <- file.path(
    collection, "warc_metadata_assembly", "provenance.nt"
  )

  original <- readLines(provenance_file)
  destination <- file.path(root, "collection.warc")

  expect_error(
    write_warc(
      destination,
      manifest,
      identifier = "https://example.org/wrong"
    ),
    "Collection identifier does not match"
  )

  expect_false(file.exists(destination))
  expect_identical(readLines(provenance_file), original)

  # Induce a failure during provenance finalisation.
  writeLines("Invalid provenance", provenance_file)

  expect_error(
    write_warc(
      destination,
      manifest,
      identifier = identifier
    ),
    "Expected one packaging activity"
  )

  expect_false(file.exists(destination))
  expect_identical(readLines(provenance_file), "Invalid provenance")
})
