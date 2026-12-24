test_that("minimal collection descriptions contain one triple", {
  result <- create_description("https://example.org/collection")

  expect_length(result, 1L)
  expect_match(result, "<https://schema.org/Collection>", fixed = TRUE)
})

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

test_that("collection membership preserves resource identifiers", {
  manifest <- data.frame(
    identifier = c("urn:example:first", "urn:example:second"),
    rel_path = c("index.html", "style.css"),
    media_type = c("text/html", "text/css")
  )

  result <- create_description(
    identifier = "https://example.org/collection",
    manifest = manifest
  )

  expect_length(result, 3L)
  expect_equal(sum(grepl("schema.org/hasPart", result)), 2L)
  expect_true(any(grepl("<urn:example:first>", result, fixed = TRUE)))
  expect_true(any(grepl("<urn:example:second>", result, fixed = TRUE)))
})

test_that("multiple roles reuse the identified agent", {
  result <- create_description(
    identifier = "https://example.org/collection",
    creator = person(
      "Josiah", "Carberry",
      role = c("aut", "cur"),
      comment = c(ORCID = "0000-0002-1825-0097")
    )
  )

  expect_length(result, 13L)
  expect_equal(sum(grepl("schema.org/Person", result)), 1L)
  expect_true(any(grepl("relators/aut", result)))
  expect_true(any(grepl("relators/cur", result)))
})

test_that("unidentified publishers receive blank nodes", {
  result <- create_description(
    identifier = "https://example.org/collection",
    publisher = "Example Press"
  )

  expect_length(result, 7L)
  expect_true(any(grepl("schema.org/Organization", result)))
  expect_true(any(grepl("^_:agent", result)))
  expect_false(any(grepl("urn:uuid:", result)))
})

test_that("collection descriptions are deterministic", {
  describe <- function() {
    create_description(
      identifier = "https://example.org/collection",
      creator = person("Josiah", "Carberry", role = "aut"),
      publisher = "Example Press"
    )
  }

  expect_identical(describe(), describe())
})
