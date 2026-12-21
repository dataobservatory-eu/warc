test_that("extraction activity is described without optional context", {
  activity <- "urn:uuid:12345678-1234-4234-8234-123456789abc"
  started <- as.POSIXct("2026-12-21 10:00:00", tz = "UTC")
  completed <- started + 5

  triples <- warc_activity_triples(
    activity_id = activity,
    source_id = "_:source",
    started_at = started,
    completed_at = completed
  )

  prov <- "http://www.w3.org/ns/prov#"
  activity <- ntriples::iri(activity)

  expected <- c(
    ntriples::n_triple(activity, "a", paste0(prov, "Activity")),
    ntriples::n_triple(activity, paste0(prov, "used"), "_:source"),
    ntriples::n_triple(
      activity, paste0(prov, "startedAtTime"), started
    ),
    ntriples::n_triple(
      activity, paste0(prov, "endedAtTime"), completed
    ),
    ntriples::n_triple(
      "_:software", "a", paste0(prov, "SoftwareAgent")
    ),
    ntriples::n_triple(
      activity, paste0(prov, "wasAssociatedWith"), "_:software"
    )
  )

  expect_length(triples, 8L)
  expect_true(all(expected %in% triples))
})

test_that("explicit contextual identifiers are preserved", {
  started <- as.POSIXct("2026-12-21 10:00:00", tz = "UTC")

  activity <- ntriples::iri("https://example.org/activity/1")
  curator <- "https://example.org/curator/1"
  storage <- "https://example.org/storage/1"
  environment <- "https://example.org/environment/1"

  triples <- warc_activity_triples(
    activity_id = activity,
    source_id = "_:source",
    started_at = started,
    completed_at = started + 5,
    storage_id = storage,
    environment_id = environment,
    curator_id = curator
  )

  prov <- "http://www.w3.org/ns/prov#"
  rico <- "https://www.ica.org/standards/RiC/ontology#"

  expected <- c(
    ntriples::n_triple(curator, "a", paste0(rico, "Agent")),
    ntriples::n_triple(curator, "a", paste0(prov, "Agent")),
    ntriples::n_triple(
      activity, paste0(prov, "wasAssociatedWith"), curator
    ),
    ntriples::n_triple(storage, "a", paste0(prov, "Entity")),
    ntriples::n_triple(activity, paste0(prov, "used"), storage),
    ntriples::n_triple(environment, "a", paste0(prov, "Entity")),
    ntriples::n_triple(activity, paste0(prov, "used"), environment)
  )

  expect_length(triples, 15L)
  expect_true(all(expected %in% triples))
  expect_false(any(grepl("urn:uuid:", triples, fixed = TRUE)))
})

test_that("explicit timezones are preserved", {
  started <- as.POSIXct(
    "2026-12-21 10:00:00",
    tz = "Europe/Budapest"
  )

  triples <- warc_activity_triples(
    activity_id = "https://example.org/activity/1",
    source_id = "_:source",
    started_at = started,
    completed_at = started + 5
  )

  expect_true(any(grepl(
    "2026-12-21T10:00:00+01:00", triples,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "2026-12-21T10:00:05+01:00", triples,
    fixed = TRUE
  )))
})

test_that("unspecified timezones are represented in UTC", {
  started <- as.POSIXct("2026-12-21 10:00:00", tz = "UTC")
  completed <- started + 5

  attr(started, "tzone") <- NULL
  attr(completed, "tzone") <- NULL

  triples <- warc_activity_triples(
    activity_id = "https://example.org/activity/1",
    source_id = "_:source",
    started_at = started,
    completed_at = completed
  )

  expect_true(any(grepl(
    "2026-12-21T10:00:00+00:00", triples,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "2026-12-21T10:00:05+00:00", triples,
    fixed = TRUE
  )))
})
