test_that("person_identifier recognises ORCID identifiers", {
  x <- person(
    "Josiah", "Carberry",
    comment = c(ORCID = "0000-0002-1825-0097")
  )

  expect_identical(
    person_identifier(x),
    "https://orcid.org/0000-0002-1825-0097"
  )
})

test_that("person_identifier recognises ROR identifiers", {
  x <- person(
    "R Foundation for Statistical Computing",
    comment = c(ROR = "05qewa988")
  )

  expect_identical(
    person_identifier(x),
    "https://ror.org/05qewa988"
  )
})

test_that("person_identifier preserves expanded identifiers", {
  identifier <- "https://orcid.org/0000-0002-1825-0097"

  x <- person(
    "Josiah", "Carberry",
    comment = c(ORCID = identifier)
  )

  expect_identical(person_identifier(x), identifier)
})

test_that("person_identifier does not invent identifiers", {
  expect_identical(
    person_identifier(person("Josiah", "Carberry")),
    NA_character_
  )
})

test_that("person_identifier requires a single person", {
  expect_error(person_identifier("Josiah Carberry"))

  expect_error(person_identifier(
    c(
      person("Josiah", "Carberry"),
      person("Jane", "Doe")
    )
  ))
})
