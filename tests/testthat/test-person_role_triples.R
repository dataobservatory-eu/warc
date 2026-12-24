test_that("person_role_triples creates a qualified relationship", {
  triples <- person_role_triples(
    subject = "https://example.org/collection",
    agent = "https://orcid.org/0000-0002-1825-0097",
    role = "cur",
    role_node = "_:role1"
  )

  expect_length(triples, 4L)

  expect_true(any(grepl(
    "<https://schema.org/contributor> _:role1",
    triples,
    fixed = TRUE
  )))

  expect_true(any(grepl(
    "<https://schema.org/Role>",
    triples,
    fixed = TRUE
  )))

  expect_true(any(grepl(
    "<http://id.loc.gov/vocabulary/relators/cur>",
    triples,
    fixed = TRUE
  )))
})

test_that("person_role_triples supports unidentified agents", {
  triples <- person_role_triples(
    subject = "https://example.org/collection",
    agent = "_:agent1",
    role = "aut",
    role_node = "_:role1"
  )

  expect_length(triples, 4L)

  expect_true(any(grepl(
    "<https://schema.org/author> _:agent1",
    triples,
    fixed = TRUE
  )))
})

test_that("person_role_triples rejects malformed roles", {
  for (role in list(
    NULL, NA_character_, "", "author",
    c("aut", "cur")
  )) {
    expect_error(
      person_role_triples(
        "https://example.org/collection",
        "_:agent1", role, "_:role1"
      ),
      "MARC relator code"
    )
  }
})
