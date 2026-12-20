test_that("WACZ verification distinguishes matching and inconsistent fixity evidence", {
  # Create two independent packages: one with consistent fixity
  # declarations and another containing an altered resource.

  fixture <- create_verifiable_wacz_fixture()
  corrupted <- create_verifiable_wacz_fixture(corrupt = TRUE)

  withr::defer(unlink(c(fixture, corrupted)))

  source_hash <- digest::digest(
    fixture,
    algo = "sha256", file = TRUE
  )

  # Verify the package with consistent declarations.

  verification <- verify_wacz(fixture)

  expect_true(verification$valid)
  expect_true(verification$resources_valid)
  expect_true(verification$manifest$valid)

  expect_equal(nrow(verification$resources), 3L)

  expect_true(all(verification$resources$exists))
  expect_true(all(verification$resources$size_valid))
  expect_true(all(verification$resources$hash_valid))
  expect_true(all(verification$resources$valid))

  # Missing signature evidence must not be interpreted as either
  # successful or unsuccessful cryptographic verification.

  expect_identical(verification$signed_hash_consistent, NA)
  expect_identical(verification$signature_verified, NA)

  # Verify that the source package remains unchanged.

  expect_identical(
    digest::digest(fixture, algo = "sha256", file = TRUE),
    source_hash
  )

  # An altered constituent must produce a negative verification
  # result rather than prevent inspection of the remaining evidence.

  failed <- verify_wacz(corrupted)

  expect_false(failed$valid)
  expect_false(failed$resources_valid)

  # The manifest itself remains intact despite resource corruption.

  expect_true(failed$manifest$valid)

  # Identify the specific resource whose fixity checks failed.

  altered <- failed$resources[
    failed$resources$path == "indexes/index.cdx",
  ]

  expect_equal(nrow(altered), 1L)
  expect_true(altered$exists)
  expect_false(altered$size_valid)
  expect_false(altered$hash_valid)
  expect_false(altered$valid)

  # The remaining resources must still verify successfully.

  unaffected <- failed$resources[
    failed$resources$path != "indexes/index.cdx",
  ]

  expect_true(all(unaffected$valid))
})
