# Resource identification -------------------------------------------------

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
    inventory <- create_inventory(manifest, save = FALSE)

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


# Inventory serialisation -------------------------------------------------

test_that("create_inventory serialises the complete collection", {
  manifest <- create_warc_manifest(
    collection_root = warc_example("delini-minimal"),
    prefix = "https://example.org/"
  )

  inventory <- create_inventory(manifest, save = FALSE)

  expect_length(inventory, 2L * nrow(manifest))
  expect_identical(
    inventory,
    create_inventory(manifest, save = FALSE)
  )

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

  expect_length(
    create_inventory(manifest, save = FALSE),
    2L
  )
})


# Metadata persistence ----------------------------------------------------

test_that("inventory serialisation can be performed without persistence", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(
    collection_root = root,
    prefix = "https://example.org/"
  )

  inventory <- create_inventory(manifest, save = FALSE)

  expect_length(inventory, 2L)
  expect_identical(list.files(root), "index.html")
  expect_false(dir.exists(
    file.path(root, "warc_metadata_assembly")
  ))
})

test_that("inventory creation initialises metadata assembly by default", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(
    collection_root = root,
    prefix = "https://example.org/"
  )

  inventory <- create_inventory(
    manifest = manifest,
    identifier = "https://example.org/collection",
    title = "Example collection",
    curator = "Example Curatorial Institute",
    held_by = "Example Archive"
  )

  assembly <- file.path(root, "warc_metadata_assembly")

  expect_true(dir.exists(assembly))

  expect_setequal(
    list.files(assembly),
    c("inventory.nt", "description.nt", "provenance.nt")
  )

  expect_identical(
    readLines(file.path(assembly, "inventory.nt"), encoding = "UTF-8"),
    inventory
  )

  description <- readLines(file.path(assembly, "description.nt"))
  provenance <- readLines(file.path(assembly, "provenance.nt"))

  expect_true(any(grepl("Example collection", description)))
  expect_true(any(grepl("Example Curatorial Institute", description)))
  expect_true(any(grepl("Example Curatorial Institute", provenance)))
  expect_true(any(grepl("ontology#hasOrHadHolder>", description)))
  expect_true(any(grepl("prov#startedAtTime>", provenance)))
  expect_false(any(grepl("prov#endedAtTime>", provenance)))

  expect_identical(
    manifest,
    create_warc_manifest(root, prefix = "https://example.org/")
  )
})

test_that("inventory creation does not overwrite existing metadata", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  create_inventory(manifest)

  assembly <- file.path(root, "warc_metadata_assembly")
  files <- list.files(assembly, full.names = TRUE)
  original <- lapply(files, readLines)

  expect_error(
    create_inventory(manifest),
    "existing metadata assembly"
  )

  expect_identical(lapply(files, readLines), original)
})


# Parameter validation ----------------------------------------------------

test_that("invalid persistence parameters are rejected", {
  manifest <- data.frame(
    identifier = "https://example.org/resource",
    rel_path = "resource",
    media_type = "application/octet-stream"
  )

  for (save in list(
    NULL,
    NA,
    logical(),
    c(TRUE, FALSE),
    "TRUE",
    1
  )) {
    expect_error(
      create_inventory(manifest, save = save),
      "Save must be TRUE or FALSE"
    )
  }
})

test_that("metadata persistence requires a collection root", {
  manifest <- data.frame(
    identifier = "https://example.org/resource",
    rel_path = "resource",
    media_type = "application/octet-stream"
  )

  expect_error(
    create_inventory(manifest, save = TRUE),
    "valid collection root"
  )
})
