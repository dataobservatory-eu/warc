# Minimal descriptions and publication year -------------------------------

test_that("minimal collection descriptions contain a publication year", {
  result <- create_description("https://example.org/collection")

  expect_length(result, 2L)
  expect_true(any(grepl(
    "<https://schema.org/Collection>", result,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    paste0(
      '"', format(Sys.Date(), "%Y"),
      '"^^<http://www.w3.org/2001/XMLSchema#gYear>'
    ),
    result,
    fixed = TRUE
  )))
})

test_that("publication years can be explicitly omitted", {
  result <- create_description(
    identifier = "https://example.org/collection",
    year = NULL
  )

  expect_length(result, 1L)
  expect_match(result, "<https://schema.org/Collection>", fixed = TRUE)
  expect_false(any(grepl("schema.org/datePublished", result)))
})

# Descriptive metadata ----------------------------------------------------

test_that("descriptive fields are serialised correctly", {
  result <- create_description(
    identifier = "https://example.org/collection",
    title = "Example collection",
    description = "A curated collection.",
    year = 2026
  )

  expect_length(result, 4L)
  expect_true(any(grepl('"Example collection"', result, fixed = TRUE)))
  expect_true(any(grepl('"A curated collection."', result, fixed = TRUE)))
  expect_true(any(grepl(
    '"2026"^^<http://www.w3.org/2001/XMLSchema#gYear>',
    result,
    fixed = TRUE
  )))
})

# Collection membership ---------------------------------------------------

test_that("collection membership preserves resource identifiers", {
  manifest <- data.frame(
    identifier = c("urn:example:first", "urn:example:second"),
    rel_path = c("index.html", "style.css"),
    media_type = c("text/html", "text/css")
  )

  result <- create_description(
    identifier = "https://example.org/collection",
    year = 2026,
    manifest = manifest
  )

  expect_length(result, 4L)
  expect_equal(sum(grepl("schema.org/hasPart", result)), 2L)
  expect_true(any(grepl("<urn:example:first>", result, fixed = TRUE)))
  expect_true(any(grepl("<urn:example:second>", result, fixed = TRUE)))
})

# Bibliographic responsibility --------------------------------------------

test_that("multiple roles reuse the identified agent", {
  result <- create_description(
    identifier = "https://example.org/collection",
    creator = utils::person(
      "Josiah", "Carberry",
      role = c("aut", "cur"),
      comment = c(ORCID = "0000-0002-1825-0097")
    ),
    year = 2026
  )

  expect_length(result, 14L)
  expect_equal(sum(grepl("schema.org/Person", result)), 1L)
  expect_true(any(grepl("relators/aut", result)))
  expect_true(any(grepl("relators/cur", result)))
})

test_that("unidentified publishers receive blank nodes", {
  result <- create_description(
    identifier = "https://example.org/collection",
    publisher = "Example Press",
    year = 2026
  )

  expect_length(result, 8L)
  expect_true(any(grepl("schema.org/Organization", result)))
  expect_true(any(grepl("^_:agent", result)))
  expect_false(any(grepl("urn:uuid:", result)))
})

# Curatorial responsibility and custody -----------------------------------

test_that("collection descriptions include curatorial responsibility", {
  result <- create_description(
    identifier = "https://example.org/collection",
    curator = utils::person(
      "Josiah", "Carberry",
      comment = c(ORCID = "0000-0002-1825-0097")
    ),
    year = 2026
  )

  expect_length(result, 10L)
  expect_true(any(grepl("relators/cur", result)))
  expect_true(any(grepl("schema.org/contributor", result)))
  expect_true(any(grepl(
    "<https://orcid.org/0000-0002-1825-0097>",
    result,
    fixed = TRUE
  )))
})

test_that("collection descriptions include custody relationships", {
  result <- create_description(
    identifier = "https://example.org/collection",
    held_by = "Example Archive",
    year = 2026
  )

  expect_length(result, 5L)
  expect_true(any(grepl("ontology#hasOrHadHolder>", result)))
  expect_true(any(grepl("Example Archive", result, fixed = TRUE)))
  expect_false(any(grepl("schema.org/publisher", result)))
})

test_that("curatorial responsibility and custody remain distinct", {
  result <- create_description(
    identifier = "https://example.org/collection",
    curator = "Example Curatorial Institute",
    held_by = "Example Archive",
    year = 2026
  )

  expect_length(result, 11L)
  expect_true(any(grepl("relators/cur", result)))
  expect_true(any(grepl("ontology#hasOrHadHolder>", result)))
  expect_false(any(grepl("schema.org/publisher", result)))
})

# Deterministic serialisation ---------------------------------------------

test_that("collection descriptions are deterministic", {
  describe <- function() {
    create_description(
      identifier = "https://example.org/collection",
      creator = utils::person("Josiah", "Carberry", role = "aut"),
      curator = "Example Curatorial Institute",
      publisher = "Example Press",
      held_by = "Example Archive",
      year = 2026
    )
  }

  expect_identical(describe(), describe())
})
