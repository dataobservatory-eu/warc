test_that("validate_inventory_manifest accepts a valid manifest", {
  manifest <- data.frame(
    identifier = "https://example.org/resource",
    rel_path = "assets/resource.jpg",
    media_type = "image/jpeg"
  )

  expect_true(validate_inventory_manifest(manifest))
})

test_that("validate_inventory_manifest rejects invalid manifests", {
  manifest <- data.frame(
    identifier = "https://example.org/resource",
    rel_path = "assets/resource.jpg",
    media_type = "image/jpeg"
  )

  expect_error(validate_inventory_manifest(NULL))
  expect_error(validate_inventory_manifest(manifest[0, ]))
  expect_error(validate_inventory_manifest(manifest[-1]))

  for (field in names(manifest)) {
    for (value in list(NA_character_, "", " ", 123)) {
      invalid <- manifest
      invalid[[field]] <- value

      expect_error(
        validate_inventory_manifest(invalid),
        "Invalid or missing"
      )
    }
  }
})

test_that("validate_inventory_manifest rejects invalid identifiers", {
  manifest <- data.frame(
    identifier = "resource",
    rel_path = "resource.jpg",
    media_type = "image/jpeg"
  )

  for (identifier in c(
    "resource",
    "https://example.org/a b",
    "<https://example.org/resource>"
  )) {
    manifest$identifier <- identifier

    expect_error(
      validate_inventory_manifest(manifest),
      "absolute IRIs"
    )
  }
})

test_that("validate_inventory_manifest rejects duplicate values", {
  manifest <- data.frame(
    identifier = c("urn:example:1", "urn:example:2"),
    rel_path = c("a.jpg", "b.jpg"),
    media_type = rep("image/jpeg", 2)
  )

  invalid <- manifest
  invalid$identifier[2] <- invalid$identifier[1]

  expect_error(
    validate_inventory_manifest(invalid),
    "identifiers must be unique"
  )

  invalid <- manifest
  invalid$rel_path[2] <- invalid$rel_path[1]

  expect_error(
    validate_inventory_manifest(invalid),
    "paths must be unique"
  )
})
