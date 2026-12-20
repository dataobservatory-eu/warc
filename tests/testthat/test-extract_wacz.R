test_that("WACZ extraction preserves package constituents and provenance", {
  # Generate an independent fixture without network access
  # or externally maintained archival resources.

  fixture <- create_wacz_fixture()
  withr::defer(unlink(fixture))

  source_hash <- digest::digest(
    fixture,
    algo = "sha256", file = TRUE
  )

  expected_files <- sort(utils::unzip(fixture, list = TRUE)$Name)

  # Extract without provenance and verify that the original
  # package structure is preserved without additional files.

  destination <- extract_wacz(fixture)
  withr::defer(unlink(destination, recursive = TRUE))

  expect_true(dir.exists(destination))

  expect_identical(
    sort(list.files(destination, recursive = TRUE, all.files = TRUE)),
    expected_files
  )

  # Verify the materialised file sizes against the ZIP inventory.
  # This is an extraction check, not WACZ manifest verification.

  inventory <- utils::unzip(fixture, list = TRUE)

  expect_equal(
    file.info(file.path(destination, inventory$Name))$size,
    inventory$Length
  )

  # Extract again with provenance enabled. Generated provenance
  # must accompany, but not replace, the original constituents.

  documented <- extract_wacz(
    fixture,
    provenance = TRUE,
    record_set_id = "urn:example:record-set:1"
  )

  withr::defer(unlink(documented, recursive = TRUE))

  provenance_file <- file.path(
    documented, ".warc", "provenance.nt"
  )

  expect_true(file.exists(provenance_file))

  expect_identical(
    sort(list.files(documented, recursive = TRUE, all.files = TRUE)),
    sort(c(expected_files, ".warc/provenance.nt"))
  )

  # Confirm that provenance generation does not alter any
  # extracted constituent or the original archival package.

  for (member in expected_files) {
    expect_identical(
      digest::digest(
        file.path(destination, member),
        algo = "sha256", file = TRUE
      ),
      digest::digest(
        file.path(documented, member),
        algo = "sha256", file = TRUE
      )
    )
  }

  expect_identical(
    digest::digest(fixture, algo = "sha256", file = TRUE),
    source_hash
  )

  # Protect existing materialisations against overwriting.

  expect_error(
    extract_wacz(fixture, destination = destination),
    "Extraction directory must be empty"
  )
})
