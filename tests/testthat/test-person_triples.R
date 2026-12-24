test_that("person_triples describes an identified person", {
  x <- person(
    "Josiah", "Carberry",
    role = "aut",
    comment = c(ORCID = "0000-0002-1825-0097")
  )

  triples <- person_triples(x, person_identifier(x))

  expect_length(triples, 3L)
  expect_true(any(grepl('"Josiah Carberry"', triples, fixed = TRUE)))
  expect_true(any(grepl('"Josiah"', triples, fixed = TRUE)))
  expect_true(any(grepl('"Carberry"', triples, fixed = TRUE)))
})

test_that("person_triples supports unidentified agents", {
  x <- person("Josiah", "Carberry")
  triples <- person_triples(x, "_:agent1")

  expect_length(triples, 3L)
  expect_true(all(startsWith(triples, "_:agent1 ")))
})

test_that("person_triples does not disclose contact details", {
  x <- person(
    "Josiah", "Carberry",
    email = "josiah@example.org",
    comment = "Private comment"
  )

  triples <- person_triples(x, "_:agent1")

  expect_false(any(grepl("example.org", triples)))
  expect_false(any(grepl("Private comment", triples)))
})
