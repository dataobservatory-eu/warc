# Provenance finalisation -------------------------------------------------

test_that("finalisation preserves existing provenance statements", {
  file <- withr::local_tempfile(fileext = ".nt")
  started <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")
  ended <- started + 60

  original <- create_provenance(
    identifier = "urn:example:assembly",
    curator = "Example Archive",
    started_at = started
  )

  writeLines(original, file)

  result <- finalise_assembly_provenance(file, ended)

  expect_length(result, length(original) + 1L)
  expect_identical(result[seq_along(original)], original)
  expect_identical(readLines(file), result)

  expect_identical(
    tail(result, 1L),
    ntriples::n_triple(
      ntriples::iri("urn:example:assembly"),
      ntriples::iri("http://www.w3.org/ns/prov#endedAtTime"),
      ended
    )
  )
})


# Temporal integrity ------------------------------------------------------

test_that("invalid end times and repeated finalisation are rejected", {
  file <- withr::local_tempfile(fileext = ".nt")
  started <- as.POSIXct("2026-12-24 10:00:00", tz = "UTC")

  original <- create_provenance(started_at = started)
  writeLines(original, file)

  expect_error(
    finalise_assembly_provenance(file, started - 60)
  )

  expect_identical(readLines(file), original)

  finalise_assembly_provenance(file, started + 60)

  expect_error(
    finalise_assembly_provenance(file, started + 120),
    "already finalised"
  )
})
