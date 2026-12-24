test_that("valid activity timestamps are accepted", {
  identifier <- "https://example.org/activity"
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  expect_true(validate_provenance_parameters(identifier, start))
  expect_true(validate_provenance_parameters(identifier, start, start))
  expect_true(validate_provenance_parameters(identifier, start, start + 60))
})

test_that("invalid activity identifiers are rejected", {
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  for (identifier in list(
    NULL, NA_character_, "", "activity",
    "https://example.org/a b"
  )) {
    expect_error(
      validate_provenance_parameters(identifier, start),
      "absolute IRI"
    )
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
    c(start, start + 60)
  )

  for (value in invalid) {
    expect_error(
      validate_provenance_parameters(identifier, value),
      "Start time"
    )

    expect_error(
      validate_provenance_parameters(identifier, start, value),
      "End time"
    )
  }
})

test_that("activities cannot end before they start", {
  start <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  expect_error(
    validate_provenance_parameters(
      "https://example.org/activity",
      started_at = start,
      ended_at = start - 60
    ),
    "cannot precede"
  )
})
