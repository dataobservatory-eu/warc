test_that("metadata assembly creates three metadata files", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(
    root,
    prefix = "https://example.org/collection/"
  )

  inventory <- create_inventory(manifest, save = FALSE)

  assembly <- initialise_metadata_assembly(
    manifest = manifest,
    inventory = inventory,
    identifier = "https://example.org/collection",
    title = "Example collection",
    started_at = as.POSIXct("2026-12-24 10:00:00", tz = "UTC")
  )

  expect_true(dir.exists(assembly))
  expect_identical(basename(assembly), "warc_metadata_assembly")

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
  expect_true(any(grepl("schema.org/hasPart", description)))
  expect_true(any(grepl("2026-12-24T10:00:00", provenance)))
  expect_false(any(grepl("prov#endedAtTime", provenance)))
})

test_that("default collection identifiers and titles are allocated", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  inventory <- create_inventory(manifest, save = FALSE)

  assembly <- initialise_metadata_assembly(manifest, inventory)

  description <- readLines(file.path(assembly, "description.nt"))
  provenance <- readLines(file.path(assembly, "provenance.nt"))

  collection_id <- sub(">.*$", ">", description[1L])
  activity_id <- sub(">.*$", ">", provenance[1L])

  expect_match(collection_id, "^<urn:uuid:")
  expect_match(activity_id, "^<urn:uuid:")
  expect_false(identical(collection_id, activity_id))

  expect_true(any(grepl(
    paste(sub("^<|>$", "", sub(">$", "", collection_id)), "archive"),
    description,
    fixed = TRUE
  )))
})

test_that("existing metadata assemblies are protected", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  inventory <- create_inventory(manifest, save = FALSE)

  assembly <- file.path(root, "warc_metadata_assembly")
  dir.create(assembly)

  description_file <- file.path(assembly, "description.nt")
  writeLines("Existing description", description_file)

  expect_error(
    initialise_metadata_assembly(manifest, inventory),
    "existing metadata assembly"
  )

  expect_identical(
    readLines(description_file),
    "Existing description"
  )
})

test_that("metadata persistence requires a collection root", {
  manifest <- data.frame(
    identifier = "https://example.org/index.html",
    rel_path = "index.html",
    media_type = "text/html"
  )

  inventory <- create_inventory(manifest, save = FALSE)

  expect_error(
    initialise_metadata_assembly(manifest, inventory),
    "valid collection root"
  )
})



# Existing assembly directories -------------------------------------------

test_that("empty assembly directories can be reused", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  inventory <- create_inventory(manifest, save = FALSE)

  assembly <- file.path(root, "warc_metadata_assembly")
  dir.create(assembly)

  observed <- initialise_metadata_assembly(
    manifest,
    inventory,
    identifier = "urn:example:collection"
  )

  expect_identical(
    observed,
    normalizePath(assembly, winslash = "/")
  )

  expect_setequal(
    list.files(assembly),
    c("inventory.nt", "description.nt", "provenance.nt")
  )

  expect_identical(
    readLines(file.path(assembly, "inventory.nt")),
    inventory
  )
})


# Assembly directory creation failure -------------------------------------

test_that("assembly creation fails safely when its path is occupied", {
  root <- withr::local_tempdir()
  source <- file.path(root, "index.html")
  writeLines("Example resource", source)

  manifest <- create_warc_manifest(root, uuid = TRUE)
  inventory <- create_inventory(manifest, save = FALSE)

  assembly <- file.path(root, "warc_metadata_assembly")
  writeLines("Existing file", assembly)

  expect_error(
    suppressWarnings(
      initialise_metadata_assembly(
        manifest,
        inventory,
        identifier = "urn:example:collection"
      )
    ),
    "Cannot create the metadata assembly directory"
  )

  expect_false(dir.exists(assembly))
  expect_identical(readLines(assembly), "Existing file")
  expect_identical(readLines(source), "Example resource")
})


# Protection of existing metadata -----------------------------------------

test_that("each existing metadata file independently prevents assembly", {
  root <- withr::local_tempdir()
  writeLines("Example resource", file.path(root, "index.html"))

  manifest <- create_warc_manifest(root, uuid = TRUE)
  inventory <- create_inventory(manifest, save = FALSE)

  assembly <- file.path(root, "warc_metadata_assembly")
  dir.create(assembly)

  for (filename in c(
    "inventory.nt",
    "description.nt",
    "provenance.nt"
  )) {
    path <- file.path(assembly, filename)
    writeLines("Existing metadata", path)

    expect_error(
      initialise_metadata_assembly(manifest, inventory),
      "existing metadata assembly"
    )

    expect_identical(readLines(path), "Existing metadata")
    expect_identical(list.files(assembly), filename)

    unlink(path)
  }
})
