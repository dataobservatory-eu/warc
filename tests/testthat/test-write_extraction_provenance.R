test_that("extraction provenance accompanies materialised resources", {
  destination <- tempfile("wacz-")
  dir.create(destination)

  source <- tempfile(fileext = ".wacz")
  writeBin(charToRaw("example package"), source)

  extracted_file <- file.path(destination, "index.html")
  writeBin(charToRaw("<html>Example</html>"), extracted_file)

  started_at <- as.POSIXct("2026-12-20 12:00:00", tz = "UTC")
  completed_at <- started_at + 1

  activity_id <- "urn:example:extraction:1"

  provenance_file <- write_extraction_provenance(
    source = source,
    destination = destination,
    extracted_files = extracted_file,
    activity_id = activity_id,
    started_at = started_at,
    completed_at = completed_at,
    record_set_id = "urn:example:record-set:1",
    record_set_label = "Experimental collection",
    curator_id = "urn:example:agent:1"
  )

  expect_true(file.exists(provenance_file))

  expect_identical(
    provenance_file,
    file.path(destination, ".warc", "provenance.nt")
  )

  triples <- readLines(provenance_file, encoding = "UTF-8")

  expect_gt(length(triples), 0L)
  expect_identical(triples, unique(triples))

  expect_true(any(grepl("prov", triples, fixed = TRUE)))
  expect_true(any(grepl("wasDerivedFrom", triples, fixed = TRUE)))
  expect_true(any(grepl("wasGeneratedBy", triples, fixed = TRUE)))
  expect_true(any(grepl(activity_id, triples, fixed = TRUE)))

  source_hash <- digest::digest(
    source,
    algo = "sha256", file = TRUE
  )

  expect_true(any(grepl(source_hash, triples, fixed = TRUE)))

  expect_error(
    write_extraction_provenance(
      source = source,
      destination = destination,
      extracted_files = extracted_file,
      activity_id = activity_id,
      started_at = started_at,
      completed_at = completed_at
    ),
    "Extraction provenance already exists"
  )

  unlink(destination, recursive = TRUE)
  unlink(source)
})


test_that("extraction provenance handles unspecified timezones", {
  destination <- tempfile("wacz-")
  dir.create(destination)

  source <- tempfile(fileext = ".wacz")
  writeBin(charToRaw("Example package"), source)

  extracted_file <- file.path(destination, "index.html")
  writeBin(charToRaw("<html>Example</html>"), extracted_file)

  # Explicitly reproduce the timezone-free Sys.time() case.
  started_at <- Sys.time()
  completed_at <- started_at + 1

  attr(started_at, "tzone") <- NULL
  attr(completed_at, "tzone") <- NULL

  provenance_file <- write_extraction_provenance(
    source = source,
    destination = destination,
    extracted_files = extracted_file,
    activity_id = "urn:example:extraction:2",
    started_at = started_at,
    completed_at = completed_at
  )

  triples <- readLines(provenance_file, encoding = "UTF-8")

  # Construct the expected RDF statements using ntriples itself.
  attr(started_at, "tzone") <- "UTC"
  attr(completed_at, "tzone") <- "UTC"

  expected_start <- ntriples::n_triple(
    ntriples::iri("urn:example:extraction:2"),
    "http://www.w3.org/ns/prov#startedAtTime",
    started_at
  )

  expected_end <- ntriples::n_triple(
    ntriples::iri("urn:example:extraction:2"),
    "http://www.w3.org/ns/prov#endedAtTime",
    completed_at
  )

  expect_true(expected_start %in% triples)
  expect_true(expected_end %in% triples)

  unlink(destination, recursive = TRUE)
  unlink(source)
})
