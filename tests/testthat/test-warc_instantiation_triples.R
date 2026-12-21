test_that("digital instantiation and fixity are described", {
  path <- withr::local_tempfile()
  writeBin(charToRaw("abc"), path)

  triples <- warc_instantiation_triples(
    id = "_:file",
    path = path,
    checksum_id = "_:checksum"
  )

  rico <- "https://www.ica.org/standards/RiC/ontology#"
  prov <- "http://www.w3.org/ns/prov#"
  spdx <- "http://spdx.org/rdf/terms#"

  hash <- paste0(
    "ba7816bf8f01cfea414140de5dae2223",
    "b00361a396177a9cb410ff61f20015ad"
  )

  expected <- c(
    ntriples::n_triple(
      "_:file", "a", paste0(rico, "Instantiation")
    ),
    ntriples::n_triple(
      "_:file", "a", paste0(prov, "Entity")
    ),
    ntriples::n_triple(
      "_:file", paste0(prov, "atLocation"),
      normalizePath(path, winslash = "/", mustWork = TRUE)
    ),
    ntriples::n_triple(
      "_:file", paste0(spdx, "checksum"), "_:checksum"
    ),
    ntriples::n_triple(
      "_:checksum", "a", paste0(spdx, "Checksum")
    ),
    ntriples::n_triple(
      "_:checksum", paste0(spdx, "algorithm"),
      paste0(spdx, "checksumAlgorithm_sha256")
    ),
    ntriples::n_triple(
      "_:checksum", paste0(spdx, "checksumValue"), hash
    )
  )

  expect_length(triples, 7L)
  expect_setequal(triples, expected)
  expect_identical(readBin(path, "raw", n = 3L), charToRaw("abc"))
})

test_that("existing instantiation identifiers are preserved", {
  path <- withr::local_tempfile()
  writeBin(charToRaw("abc"), path)

  id <- ntriples::iri("https://example.org/instantiation/1")

  triples <- warc_instantiation_triples(
    id = id,
    path = path,
    checksum_id = "_:checksum"
  )

  expect_length(triples, 7L)
  expect_true(any(startsWith(
    triples, "<https://example.org/instantiation/1> "
  )))
  expect_false(any(grepl("urn:uuid:", triples, fixed = TRUE)))
})

test_that("missing files cannot be described", {
  path <- tempfile()

  expect_error(
    warc_instantiation_triples(
      id = "_:file",
      path = path,
      checksum_id = "_:checksum"
    )
  )
})
