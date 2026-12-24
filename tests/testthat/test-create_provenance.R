# Activity timestamps -----------------------------------------------------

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


# Activity identification -------------------------------------------------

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

# Curatorial responsibility -----------------------------------------------

test_that("identified curators are associated with the activity", {
  curator <- utils::person(
    given = "Josiah",
    family = "Carberry",
    role = "cur",
    comment = c(ORCID = "0000-0002-1825-0097")
  )

  result <- create_provenance(
    identifier = "https://example.org/activity",
    curator = curator
  )

  expect_true(any(grepl(
    paste(
      "<https://example.org/activity>",
      "<http://www.w3.org/ns/prov#wasAssociatedWith>",
      "<https://orcid.org/0000-0002-1825-0097> ."
    ),
    result,
    fixed = TRUE
  )))

  expect_true(any(grepl(
    paste(
      "<https://orcid.org/0000-0002-1825-0097>",
      "<http://www.w3.org/1999/02/22-rdf-syntax-ns#type>",
      "<http://www.w3.org/ns/prov#Agent> ."
    ),
    result,
    fixed = TRUE
  )))
})

test_that("organisational curators can be supplied as character strings", {
  result <- create_provenance(
    identifier = "https://example.org/activity",
    curator = "Example Archive"
  )

  expect_true(any(grepl("Example Archive", result, fixed = TRUE)))
  expect_true(any(grepl("schema.org/Organization>", result)))

  associations <- grep(
    "prov#wasAssociatedWith>", result,
    value = TRUE
  )

  expect_length(associations, 3L)
})

# Deterministic serialisation ---------------------------------------------

test_that("explicit provenance descriptions are deterministic", {
  describe <- function() {
    create_provenance(
      identifier = "https://example.org/activity",
      started_at = as.POSIXct("2026-12-24 10:00:00", tz = "UTC"),
      curator = "Example Archive"
    )
  }

  expect_identical(describe(), describe())
})
