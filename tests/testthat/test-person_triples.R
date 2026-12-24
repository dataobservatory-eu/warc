test_that("person_triples describes organisations", {
  agents <- c(
    person("R Core Team"),
    person(
      "R Foundation for Statistical Computing",
      comment = c(ROR = "05qewa988")
    )
  )

  for (i in seq_along(agents)) {
    triples <- person_triples(agents[i], "_:agent1")

    expect_length(triples, 2L)
    expect_true(any(grepl(
      "<https://schema.org/Organization>",
      triples,
      fixed = TRUE
    )))
    expect_false(any(grepl("givenName|familyName", triples)))
  }
})

test_that("ORCID takes precedence over name structure", {
  x <- person(
    "Josiah Carberry",
    comment = c(ORCID = "0000-0002-1825-0097")
  )

  triples <- person_triples(x, person_identifier(x))

  expect_true(any(grepl(
    "<https://schema.org/Person>",
    triples,
    fixed = TRUE
  )))
})
