test_that("curators receive the MARC curator role", {
  curator <- utils::person(
    given = "Josiah",
    family = "Carberry",
    comment = c(ORCID = "0000-0002-1825-0097")
  )

  statements <- description_agent_triples(
    subject = ntriples::iri("https://example.org/collection"),
    curator = curator
  )

  expect_length(statements, 8L)
  expect_true(any(grepl("schema.org/contributor", statements)))
  expect_true(any(grepl("vocabulary/relators/cur>", statements)))
  expect_true(any(grepl(
    "https://orcid.org/0000-0002-1825-0097",
    statements,
    fixed = TRUE
  )))
})

test_that("holders receive a direct RiC-O relationship", {
  statements <- description_agent_triples(
    subject = ntriples::iri("https://example.org/collection"),
    held_by = "Example Archive"
  )

  expect_length(statements, 3L)

  expect_true(any(grepl(
    "ontology#hasOrHadHolder> _:agent1",
    statements,
    fixed = TRUE
  )))

  expect_true(any(grepl("schema.org/Organization", statements)))
  expect_true(any(grepl("Example Archive", statements)))
  expect_false(any(grepl("schema.org/Role>", statements)))
})

test_that("holder authority identifiers are preserved", {
  holder <- utils::person(
    given = "R Foundation",
    comment = c(ROR = "05qewa988")
  )

  statements <- description_agent_triples(
    subject = ntriples::iri("https://example.org/collection"),
    held_by = holder
  )

  expect_true(any(grepl(
    "ontology#hasOrHadHolder> <https://ror.org/05qewa988>",
    statements,
    fixed = TRUE
  )))
})

test_that("curation and custody remain distinct relationships", {
  statements <- description_agent_triples(
    subject = ntriples::iri("https://example.org/collection"),
    curator = "Example Curatorial Institute",
    held_by = "Example Archive"
  )

  expect_length(statements, 9L)
  expect_true(any(grepl("vocabulary/relators/cur>", statements)))
  expect_true(any(grepl(
    "ontology#hasOrHadHolder> _:agent2",
    statements,
    fixed = TRUE
  )))
})

test_that("explicit curator parameters override bibliographic roles", {
  curator <- utils::person("Josiah", "Carberry", role = "aut")

  statements <- description_agent_triples(
    subject = ntriples::iri("https://example.org/collection"),
    curator = curator
  )

  expect_true(any(grepl("vocabulary/relators/cur>", statements)))
  expect_false(any(grepl("vocabulary/relators/aut>", statements)))
})
