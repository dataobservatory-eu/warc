# Metadata record preparation ---------------------------------------------

test_that("assembly metadata is prepared for WARC writing", {
  root <- withr::local_tempdir()
  writeLines("Example", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  identifier <- "https://example.org/collection"

  create_inventory(manifest, identifier = identifier)

  result <- prepare_assembly_resources(manifest, identifier)

  expect_equal(nrow(result), 3L)
  expect_identical(
    basename(result$file),
    c("inventory.nt", "description.nt", "provenance.nt")
  )
  expect_true(all(result$target_uri == identifier))
  expect_true(all(result$record_type == "metadata"))
  expect_true(all(result$media_type == "application/n-triples"))
  expect_true(all(file.exists(result$file)))
})


# Optional metadata -------------------------------------------------------

test_that("supplied rights metadata is included before provenance", {
  root <- withr::local_tempdir()
  writeLines("Example", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  identifier <- "https://example.org/collection"

  create_inventory(manifest, identifier = identifier)

  file.create(file.path(
    root, "warc_metadata_assembly", "rights.nt"
  ))

  result <- prepare_assembly_resources(manifest, identifier)

  expect_identical(
    basename(result$file),
    c("inventory.nt", "description.nt", "rights.nt", "provenance.nt")
  )
})


# Assembly completeness ---------------------------------------------------

test_that("missing or incomplete assemblies are rejected", {
  root <- withr::local_tempdir()
  writeLines("Example", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  identifier <- "https://example.org/collection"

  expect_error(
    prepare_assembly_resources(manifest, identifier),
    "Metadata assembly directory does not exist"
  )

  dir.create(file.path(root, "warc_metadata_assembly"))

  expect_error(
    prepare_assembly_resources(manifest, identifier),
    "Incomplete metadata assembly"
  )
})
