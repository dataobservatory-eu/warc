test_that("a curated collection produces a four-column manifest", {
  root <- warc_example("delini-minimal")

  manifest <- suppressMessages(create_warc_manifest(root))

  expect_s3_class(manifest, "data.frame")

  expect_named(manifest, c(
    "rel_path", "extension", "media_type", "identifier"
  ))

  expect_equal(nrow(manifest), 4L)

  expect_setequal(manifest$rel_path, c(
    "about.html",
    "assets/farmhouse.jpg",
    "index.html",
    "style.css"
  ))

  expect_identical(
    attr(manifest, "collection_root"),
    normalizePath(root, winslash = "/")
  )

  expect_identical(
    attr(manifest, "rel_root"),
    "delini-minimal"
  )

  photograph <- manifest$rel_path == "assets/farmhouse.jpg"

  expect_identical(manifest$extension[photograph], "jpg")
  expect_identical(manifest$media_type[photograph], "image/jpeg")
})

test_that("manual identification leaves identifiers unassigned", {
  root <- warc_example("delini-minimal")

  expect_message(
    manifest <- create_warc_manifest(root),
    "Supply resource identifiers"
  )

  expect_identical(
    manifest$identifier,
    rep(NA_character_, 4L)
  )
})

test_that("path-based identification preserves resource addresses", {
  root <- warc_example("delini-minimal")
  prefix <- "https://demo.reprex.nl/collections/delini-minimal/"

  manifest <- suppressMessages(
    create_warc_manifest(root, prefix = prefix)
  )

  expect_identical(
    manifest$identifier,
    paste0(prefix, manifest$rel_path)
  )
})

test_that("namespace-based identification retains the namespace", {
  root <- warc_example("delini-minimal")
  namespace <- "https://id.reprex.nl/delini-minimal#"

  manifest <- suppressMessages(
    create_warc_manifest(root, namespace = namespace)
  )

  expect_identical(
    attr(manifest, "namespace"),
    namespace
  )

  expect_true(all(is.na(manifest$identifier)))
})

test_that("UUID identification assigns unique resource identifiers", {
  root <- warc_example("delini-minimal")

  manifest <- suppressMessages(
    create_warc_manifest(root, uuid = TRUE)
  )

  expect_true(all(grepl(
    "^urn:uuid:[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$",
    manifest$identifier
  )))

  expect_equal(anyDuplicated(manifest$identifier), 0L)
})

test_that("relative collection roots are accepted", {
  root <- warc_example("delini-minimal")
  withr::local_dir(dirname(root))

  manifest <- suppressMessages(
    create_warc_manifest("delini-minimal")
  )

  expect_identical(
    attr(manifest, "rel_root"),
    "delini-minimal"
  )

  expect_equal(nrow(manifest), 4L)
})

test_that("empty collections are rejected", {
  root <- withr::local_tempdir()

  expect_error(
    create_warc_manifest(root),
    "contains no files"
  )
})

test_that("invalid identification parameters are rejected", {
  root <- warc_example("delini-minimal")

  expect_error(
    create_warc_manifest(root, uuid = NA),
    "uuid"
  )

  expect_error(
    create_warc_manifest(root, prefix = "example.org/"),
    "prefix"
  )

  expect_error(
    create_warc_manifest(
      root,
      prefix = "https://example.org/",
      uuid = TRUE
    ),
    "Use only one"
  )
})

## Assembly metadata tests ------------------------------------

test_that("assembly metadata is excluded from resource manifests", {
  root <- withr::local_tempdir()

  writeLines("Example resource", file.path(root, "index.html"))

  assembly <- file.path(root, "warc_metadata_assembly")
  dir.create(assembly)

  writeLines("Inventory", file.path(assembly, "inventory.nt"))
  writeLines("Description", file.path(assembly, "description.nt"))
  writeLines("Provenance", file.path(assembly, "provenance.nt"))

  manifest <- create_warc_manifest(root)

  expect_identical(manifest$rel_path, "index.html")
})

test_that("only the root-level assembly directory is reserved", {
  root <- withr::local_tempdir()

  nested <- file.path(root, "assets", "warc_metadata_assembly")
  dir.create(nested, recursive = TRUE)

  writeLines("Example resource", file.path(nested, "example.txt"))

  manifest <- create_warc_manifest(root)

  expect_identical(
    manifest$rel_path,
    "assets/warc_metadata_assembly/example.txt"
  )
})

test_that("assembly metadata alone does not constitute a collection", {
  root <- withr::local_tempdir()

  assembly <- file.path(root, "warc_metadata_assembly")
  dir.create(assembly)

  writeLines("Description", file.path(assembly, "description.nt"))

  expect_error(
    create_warc_manifest(root),
    "contains no files"
  )
})
