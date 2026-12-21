test_that("captured resources retain their original identities", {
  triples <- warc_resource_triples(
    record = "_:record",
    instantiation = "_:file",
    record_id = "<urn:uuid:12345678-1234-1234-1234-123456789abc>",
    target_uri = "https://example.org/index.html",
    source_id = "_:warc"
  )

  expect_type(triples, "character")

  expect_true(all(c(
    paste0(
      "_:record <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> ",
      "<https://www.ica.org/standards/RiC/ontology#Record> ."
    ),
    paste0(
      "_:record <http://www.w3.org/ns/prov#specializationOf> ",
      "<https://example.org/index.html> ."
    ),
    paste0(
      "_:record ",
      "<https://www.ica.org/standards/RiC/ontology#",
      "hasOrHadDigitalInstantiation> _:file ."
    ),
    paste0(
      "_:file <http://www.w3.org/ns/prov#wasDerivedFrom> ",
      "<urn:uuid:12345678-1234-1234-1234-123456789abc> ."
    )
  ) %in% triples))

  expect_length(triples, 9L)
})

test_that("missing identifiers do not cause identifier minting", {
  triples <- warc_resource_triples(
    record = "_:record",
    instantiation = "_:file",
    record_id = NA_character_,
    target_uri = NA_character_,
    source_id = "_:warc"
  )

  expect_length(triples, 6L)
  expect_false(any(grepl("urn:uuid:", triples, fixed = TRUE)))
  expect_false(any(grepl("specializationOf", triples)))

  expect_true(paste0(
    "_:file <http://www.w3.org/ns/prov#wasDerivedFrom> ",
    "_:warc ."
  ) %in% triples)
})

test_that("non-HTTP target URIs remain IRIs", {
  triples <- warc_resource_triples(
    record = "_:record",
    instantiation = "_:file",
    record_id = NA_character_,
    target_uri = "urn:example:resource",
    source_id = "_:warc"
  )

  expect_true(paste0(
    "_:record <http://www.w3.org/ns/prov#specializationOf> ",
    "<urn:example:resource> ."
  ) %in% triples)
})

test_that("empty identifiers are treated as missing", {
  triples <- warc_resource_triples(
    record = "_:record",
    instantiation = "_:file",
    record_id = "",
    target_uri = "",
    source_id = "_:warc"
  )

  expect_length(triples, 6L)
  expect_false(any(grepl("<>", triples, fixed = TRUE)))
})
