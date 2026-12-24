# Activity identification -------------------------------------------------

test_that("valid activity identifiers are accepted", {
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  for (identifier in c(
    "https://example.org/activity",
    "urn:example:packaging",
    "urn:uuid:00000000-0000-4000-8000-000000000001"
  )) {
    expect_true(validate_provenance_parameters(
      identifier = identifier,
      started_at = start
    ))
  }
})

test_that("invalid activity identifiers are rejected", {
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  for (identifier in list(
    NULL,
    NA_character_,
    character(),
    "",
    "activity",
    "https://example.org/a b",
    "<https://example.org/activity>",
    c("urn:example:a", "urn:example:b"),
    123
  )) {
    expect_error(
      validate_provenance_parameters(
        identifier = identifier,
        started_at = start
      ),
      "absolute IRI"
    )
  }
})


# Curatorial responsibility -----------------------------------------------

test_that("valid curatorial agents are accepted", {
  identifier <- "https://example.org/activity"
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  curator <- utils::person(
    given = "Josiah",
    family = "Carberry",
    role = "cur",
    comment = c(ORCID = "0000-0002-1825-0097")
  )

  organisation <- utils::person(
    given = "R Foundation",
    comment = c(ROR = "05qewa988")
  )

  for (agent in list(
    NULL,
    curator,
    organisation,
    c(curator, organisation),
    "Example Archive"
  )) {
    expect_true(validate_provenance_parameters(
      identifier = identifier,
      curator = agent,
      started_at = start
    ))
  }
})

test_that("invalid curatorial agents are rejected", {
  identifier <- "https://example.org/activity"
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  for (curator in list(
    NA_character_,
    character(),
    "",
    "   ",
    c("First Archive", "Second Archive"),
    123,
    TRUE,
    list(name = "Example Archive")
  )) {
    expect_error(
      validate_provenance_parameters(
        identifier = identifier,
        curator = curator,
        started_at = start
      ),
      "Invalid curator"
    )
  }
})


# Activity timestamps -----------------------------------------------------

test_that("valid activity timestamps are accepted", {
  identifier <- "https://example.org/activity"
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  for (end in list(NULL, start, start + 60)) {
    expect_true(validate_provenance_parameters(
      identifier = identifier,
      started_at = start,
      ended_at = end
    ))
  }
})

test_that("invalid timestamps are rejected", {
  identifier <- "https://example.org/activity"
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  invalid <- list(
    "2026-12-24",
    as.Date("2026-12-24"),
    as.POSIXct(NA_character_),
    as.POSIXct(Inf, origin = "1970-01-01", tz = "UTC"),
    as.POSIXct(character(), tz = "UTC"),
    c(start, start + 60),
    123
  )

  for (value in invalid) {
    expect_error(
      validate_provenance_parameters(
        identifier = identifier,
        started_at = value
      ),
      "Invalid activity start time"
    )

    expect_error(
      validate_provenance_parameters(
        identifier = identifier,
        started_at = start,
        ended_at = value
      ),
      "Invalid activity end time"
    )
  }
})

test_that("activity start time cannot be NULL", {
  expect_error(
    validate_provenance_parameters(
      identifier = "https://example.org/activity",
      started_at = NULL
    ),
    "Invalid activity start time"
  )
})


# Temporal consistency ----------------------------------------------------

test_that("activities cannot end before they start", {
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  expect_error(
    validate_provenance_parameters(
      identifier = "https://example.org/activity",
      started_at = start,
      ended_at = start - 60
    ),
    "cannot end before it starts"
  )
})

test_that("timestamps are compared independently of time zones", {
  start <- as.POSIXct(
    "2026-12-24 10:00:00",
    tz = "UTC"
  )

  end <- as.POSIXct(
    "2026-12-24 11:00:00",
    tz = "Europe/Budapest"
  )

  expect_true(validate_provenance_parameters(
    identifier = "https://example.org/activity",
    started_at = start,
    ended_at = end
  ))
})
