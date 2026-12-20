test_that("WACZ observation preserves package structure and declarations", {
  # Generate an independent synthetic package. Observation must
  # not modify the source or persistently materialise its contents.

  fixture <- create_wacz_fixture()
  withr::defer(unlink(fixture))

  source_hash <- digest::digest(
    fixture,
    algo = "sha256", file = TRUE
  )

  observation <- observe_wacz(fixture)

  # Verify the public return structure.

  expect_type(observation, "list")

  expect_named(
    observation,
    c(
      "file", "bytes", "inventory",
      "datapackage", "datapackage_digest"
    )
  )

  # Verify independently observable filesystem characteristics.

  expect_identical(
    observation$file,
    normalizePath(fixture, winslash = "/")
  )

  expect_equal(observation$bytes, file.size(fixture))

  # The ZIP inventory describes package constituents.
  # These are declarations, not independently verified file sizes.

  expect_s3_class(observation$inventory, "data.frame")

  expect_setequal(
    observation$inventory$Name,
    c(
      "datapackage.json",
      "datapackage-digest.json",
      "archive/data.warc.gz",
      "indexes/index.cdx",
      "pages/pages.jsonl"
    )
  )

  # Preserve the metadata declared by the package creator.
  # The synthetic fixture deliberately contains only minimal
  # declarations and does not claim WACZ conformance.

  expect_identical(
    observation$datapackage$profile,
    "data-package"
  )

  expect_identical(
    observation$datapackage$wacz_version,
    "1.1.1"
  )

  # An empty JSON object is preserved as an empty named list.
  # This is distinct from NULL, which represents an absent
  # digest metadata file.

  expect_identical(
    observation$datapackage_digest,
    setNames(list(), character(0))
  )

  # Observation must leave the original archival package unchanged.

  expect_identical(
    digest::digest(fixture, algo = "sha256", file = TRUE),
    source_hash
  )

  # Reject inappropriate filesystem resources.

  expect_error(
    observe_wacz(tempdir()),
    "The source must be a WACZ file"
  )

  empty_file <- tempfile(fileext = ".wacz")
  file.create(empty_file)
  withr::defer(unlink(empty_file))

  expect_error(
    observe_wacz(empty_file),
    "WACZ file is empty or unreadable"
  )
})
