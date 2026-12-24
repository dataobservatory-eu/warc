test_that("ongoing activities have no end time", {
  result <- create_provenance(
    identifier = "https://example.org/activity",
    started_at = as.POSIXct("2026-12-24 10:00:00", tz = "UTC")
  )

  expect_length(result, 12L)
  expect_true(any(grepl("prov#Activity", result)))
  expect_true(any(grepl("prov#startedAtTime", result)))
  expect_false(any(grepl("prov#endedAtTime", result)))
})

test_that("completed activities have both timestamps", {
  result <- create_provenance(
    identifier = "https://example.org/activity",
    started_at = as.POSIXct("2026-12-24 10:00:00", tz = "UTC"),
    ended_at = as.POSIXct("2026-12-24 10:05:00", tz = "UTC")
  )

  expect_length(result, 13L)
  expect_true(any(grepl("prov#startedAtTime", result)))
  expect_true(any(grepl("prov#endedAtTime", result)))
  expect_true(any(grepl("2026-12-24T10:00:00", result)))
  expect_true(any(grepl("2026-12-24T10:05:00", result)))
})

test_that("activity identifiers are allocated when absent", {
  result <- create_provenance()

  expect_true(any(grepl("^<urn:uuid:", result)))
  expect_true(any(grepl("prov#startedAtTime", result)))
})

test_that("explicit activity identifiers are preserved", {
  result <- create_provenance(
    identifier = "urn:example:packaging"
  )

  expect_true(any(grepl(
    "<urn:example:packaging>", result,
    fixed = TRUE
  )))
  expect_false(any(grepl("urn:uuid:", result)))
})

test_that("explicit provenance descriptions are deterministic", {
  describe <- function() {
    create_provenance(
      identifier = "https://example.org/activity",
      started_at = as.POSIXct("2026-12-24 10:00:00", tz = "UTC")
    )
  }

  expect_identical(describe(), describe())
})
