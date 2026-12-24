# Manifest translation ----------------------------------------------------

test_that("collection resources are prepared for WARC writing", {
  manifest <- create_warc_manifest(
    collection_root = warc_example("delini-minimal"),
    prefix = "https://example.org/collection/"
  )

  result <- prepare_collection_resources(manifest)

  expect_equal(nrow(result), nrow(manifest))
  expect_identical(result$target_uri, manifest$identifier)
  expect_identical(result$media_type, manifest$media_type)
  expect_true(all(result$record_type == "resource"))
  expect_true(all(file.exists(result$file)))
})


# Collection boundaries ---------------------------------------------------

test_that("collection preparation requires a valid root", {
  manifest <- data.frame(
    identifier = "urn:example:resource",
    rel_path = "index.html",
    media_type = "text/html"
  )

  expect_error(
    prepare_collection_resources(manifest),
    "valid collection root"
  )
})

test_that("invalid collection-relative paths are rejected", {
  root <- withr::local_tempdir()
  writeLines("Example", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)

  for (path in c(
    "../index.html",
    "/index.html",
    "C:/index.html",
    "assets/../../index.html",
    "warc_metadata_assembly/inventory.nt"
  )) {
    manifest$rel_path <- path

    expect_error(
      prepare_collection_resources(manifest),
      "Invalid collection-relative resource path"
    )
  }
})
