test_that("minimal collection descriptions are accepted", {
  expect_true(validate_description_parameters(
    identifier = "https://example.org/collection"
  ))
})

test_that("invalid collection identifiers are rejected", {
  for (identifier in list(NULL, NA_character_, "",
                          "collection", "https://example.org/a b")) {
    expect_error(
      validate_description_parameters(identifier),
      "absolute IRI"
    )
  }
})

test_that("invalid descriptive fields are rejected", {
  identifier <- "https://example.org/collection"

  for (value in list(NA_character_, "", " ", 123, c("a", "b"))) {
    expect_error(
      validate_description_parameters(identifier, title = value),
      "Invalid title"
    )

    expect_error(
      validate_description_parameters(identifier, description = value),
      "Invalid description"
    )
  }
})

test_that("bibliographic agents are validated", {
  identifier <- "https://example.org/collection"

  expect_true(validate_description_parameters(
    identifier,
    creator = person("Josiah", "Carberry"),
    publisher = "Example Press"
  ))

  expect_error(
    validate_description_parameters(identifier, creator = "Author"),
    "person object"
  )

  expect_error(
    validate_description_parameters(identifier, publisher = 123),
    "Invalid publisher"
  )
})

test_that("publication years are validated", {
  identifier <- "https://example.org/collection"

  for (year in list(2026, "2026")) {
    expect_true(validate_description_parameters(
      identifier, year = year
    ))
  }

  for (year in list(NA, "", "26", 2026.5, c(2025, 2026))) {
    expect_error(
      validate_description_parameters(identifier, year = year),
      "four-digit"
    )
  }
})

test_that("collections cannot include themselves", {
  identifier <- "https://example.org/collection"

  manifest <- data.frame(
    identifier = identifier,
    rel_path = "index.html",
    media_type = "text/html"
  )

  expect_error(
    validate_description_parameters(
      identifier, manifest = manifest
    ),
    "cannot include itself"
  )
})
