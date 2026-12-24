# Optional curatorial responsibility --------------------------------------

test_that("absent curators produce no statements", {
  subject <- ntriples::iri("https://example.org/activity")

  expect_identical(
    curator_agent_triples(subject),
    character()
  )

  expect_identical(
    curator_agent_triples(subject, curator = NULL),
    character()
  )
})


# Identified curatorial agents --------------------------------------------

test_that("personal curator identifiers are preserved", {
  subject <- ntriples::iri("https://example.org/activity")

  curator <- utils::person(
    given = "Josiah",
    family = "Carberry",
    role = "cur",
    comment = c(ORCID = "0000-0002-1825-0097")
  )

  result <- curator_agent_triples(subject, curator)

  expect_length(result, 6L)

  expect_true(ntriples::n_triple(
    subject,
    ntriples::iri("http://www.w3.org/ns/prov#wasAssociatedWith"),
    ntriples::iri("https://orcid.org/0000-0002-1825-0097")
  ) %in% result)

  expect_true(ntriples::n_triple(
    ntriples::iri("https://orcid.org/0000-0002-1825-0097"),
    "a",
    ntriples::iri("http://www.w3.org/ns/prov#Agent")
  ) %in% result)

  expect_true(any(grepl("schema.org/Person>", result)))
  expect_false(any(grepl("_:curator", result)))
})

test_that("organisational curator identifiers are preserved", {
  subject <- ntriples::iri("https://example.org/activity")

  curator <- utils::person(
    given = "R Foundation",
    comment = c(ROR = "05qewa988")
  )

  result <- curator_agent_triples(subject, curator)

  expect_length(result, 4L)

  expect_true(ntriples::n_triple(
    subject,
    ntriples::iri("http://www.w3.org/ns/prov#wasAssociatedWith"),
    ntriples::iri("https://ror.org/05qewa988")
  ) %in% result)

  expect_true(any(grepl("schema.org/Organization>", result)))
})


# Unidentified curatorial agents ------------------------------------------

test_that("unidentified personal curators receive blank nodes", {
  subject <- ntriples::iri("https://example.org/activity")
  curator <- utils::person("Josiah", "Carberry")

  result <- curator_agent_triples(subject, curator)

  expect_length(result, 6L)

  expect_true(ntriples::n_triple(
    subject,
    ntriples::iri("http://www.w3.org/ns/prov#wasAssociatedWith"),
    "_:curator1"
  ) %in% result)

  expect_false(any(grepl("urn:uuid:", result)))
})

test_that("character shorthand describes organisational curators", {
  subject <- ntriples::iri("https://example.org/activity")

  result <- curator_agent_triples(subject, "Example Archive")

  expect_length(result, 4L)

  expect_true(any(grepl("Example Archive", result, fixed = TRUE)))
  expect_true(any(grepl("schema.org/Organization>", result)))
  expect_true(any(grepl("prov#Agent>", result)))
  expect_true(any(grepl("prov#wasAssociatedWith> _:curator1", result)))
})


# Multiple curatorial agents ----------------------------------------------

test_that("multiple unidentified curators receive distinct blank nodes", {
  subject <- ntriples::iri("https://example.org/activity")

  curators <- c(
    utils::person("Josiah", "Carberry"),
    utils::person(given = "Example Archive")
  )

  result <- curator_agent_triples(subject, curators)

  expect_length(result, 10L)

  associations <- grep(
    "prov#wasAssociatedWith>", result,
    value = TRUE
  )

  expect_length(associations, 2L)
  expect_true(any(grepl("_:curator1", associations)))
  expect_true(any(grepl("_:curator2", associations)))
})


# Deterministic serialisation ---------------------------------------------

test_that("curatorial provenance is deterministic", {
  subject <- ntriples::iri("https://example.org/activity")
  curator <- utils::person("Josiah", "Carberry")

  expect_identical(
    curator_agent_triples(subject, curator),
    curator_agent_triples(subject, curator)
  )
})
