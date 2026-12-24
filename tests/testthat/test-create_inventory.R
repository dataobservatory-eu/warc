test_that("create_inventory supports different identification strategies", {
  manifest <- data.frame(
    rel_path = "assets/farmhouse.jpg",
    extension = "jpg",
    media_type = "image/jpeg",
    identifier = NA_character_
  )

  identifiers <- c(
    "https://example.org/assets/farmhouse.jpg",
    "urn:uuid:550e8400-e29b-41d4-a716-446655440002",
    "https://example.org/collection#farmhouse",
    "https://www.wikidata.org/entity/Q42"
  )

  for (identifier in identifiers) {
    manifest$identifier <- identifier
    inventory <- create_inventory(manifest)

    expect_type(inventory, "character")
    expect_length(inventory, 2L)

    expect_true(all(startsWith(
      inventory, paste0("<", identifier, "> ")
    )))

    expect_true(any(grepl(
      '<https://schema.org/name> "assets/farmhouse.jpg"',
      inventory,
      fixed = TRUE
    )))

    expect_true(any(grepl(
      '<https://schema.org/encodingFormat> "image/jpeg"',
      inventory,
      fixed = TRUE
    )))
  }
})

test_that("create_inventory serialises the complete collection", {
  manifest <- create_warc_manifest(
    collection_root = warc_example("delini-minimal"),
    prefix = "https://example.org/"
  )

  inventory <- create_inventory(manifest)

  expect_length(inventory, 2L * nrow(manifest))
  expect_identical(inventory, create_inventory(manifest))

  expect_false(any(grepl(
    attr(manifest, "collection_root"),
    inventory,
    fixed = TRUE
  )))
})

test_that("create_inventory does not require filename extensions", {
  manifest <- data.frame(
    identifier = "https://example.org/resource",
    rel_path = "resource",
    media_type = "application/octet-stream"
  )

  expect_length(create_inventory(manifest), 2L)
})
