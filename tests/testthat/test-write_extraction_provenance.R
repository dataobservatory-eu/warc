test_that("extraction provenance describes archival resources and their materialisation", {
  # Create an isolated, synthetic archival package and extraction
  # directory. These fixtures test provenance generation independently
  # of ZIP extraction, WARC parsing and network access.

  destination <- tempfile("wacz-")
  dir.create(destination)

  source <- tempfile(fileext = ".wacz")
  writeBin(charToRaw("Example package"), source)

  # Represent two different documentary resources:
  # a subordinate WARC Record Set and a supporting manifest Record.

  dir.create(file.path(destination, "archive"))

  warc_file <- file.path(destination, "archive", "data.warc.gz")
  manifest_file <- file.path(destination, "datapackage.json")

  writeBin(charToRaw("Example WARC content"), warc_file)
  writeBin(charToRaw('{"title":"Experimental collection"}'), manifest_file)

  extracted_files <- c(warc_file, manifest_file)

  # Ensure that temporary resources are removed even if a test fails.

  withr::defer(unlink(destination, recursive = TRUE))
  withr::defer(unlink(source))

  # Use deterministic timestamps and explicitly supplied identifiers.
  # The extraction must preserve these identifiers rather than mint
  # replacements for existing documentary resources or agents.

  started_at <- as.POSIXct("2026-12-20 12:00:00", tz = "UTC")
  completed_at <- started_at + 1

  activity_id <- "urn:example:extraction:1"
  record_set_id <- "urn:example:record-set:1"
  curator_id <- "urn:example:agent:1"
  storage_id <- "urn:example:storage:1"
  environment_id <- "urn:example:environment:1"

  provenance_file <- write_extraction_provenance(
    source = source,
    destination = destination,
    extracted_files = extracted_files,
    activity_id = activity_id,
    started_at = started_at,
    completed_at = completed_at,
    record_set_id = record_set_id,
    record_set_label = "Experimental collection",
    record_set_description = "A synthetic archival aggregation",
    curator_id = curator_id,
    storage_id = storage_id,
    environment_id = environment_id
  )

  # The generated provenance accompanies the extracted resources
  # but remains distinguishable from original package constituents.

  expect_true(file.exists(provenance_file))

  expect_identical(
    provenance_file,
    file.path(
      normalizePath(destination, winslash = "/"),
      ".warc",
      "provenance.nt"
    )
  )

  triples <- readLines(provenance_file, encoding = "UTF-8")

  expect_gt(length(triples), 0L)
  expect_identical(triples, unique(triples))

  # Use established namespace IRIs to construct exact expectations.
  # This tests the meaning and direction of the RDF relationships,
  # rather than merely checking whether predicate names occur.

  rico <- "https://www.ica.org/standards/RiC/ontology#"
  prov <- "http://www.w3.org/ns/prov#"
  dct <- "http://purl.org/dc/terms/"
  rdfs <- "http://www.w3.org/2000/01/rdf-schema#"
  spdx <- "http://spdx.org/rdf/terms#"

  activity <- ntriples::iri(activity_id)
  record_set <- ntriples::iri(record_set_id)
  curator <- ntriples::iri(curator_id)

  # Verify the intellectual arrangement independently of the
  # material representation. The WACZ Record Set aggregates a
  # subordinate WARC Record Set and a supporting manifest Record.

  expected_archival <- c(
    ntriples::n_triple(
      record_set, "a", paste0(rico, "RecordSet")
    ),
    ntriples::n_triple(
      record_set, paste0(rdfs, "label"),
      "Experimental collection"
    ),
    ntriples::n_triple(
      record_set, paste0(dct, "description"),
      "A synthetic archival aggregation"
    ),
    ntriples::n_triple(
      "_:record1", "a", paste0(rico, "RecordSet")
    ),
    ntriples::n_triple(
      "_:record2", "a", paste0(rico, "Record")
    ),
    ntriples::n_triple(
      record_set, paste0(rico, "includesOrIncluded"),
      "_:record1"
    ),
    ntriples::n_triple(
      record_set, paste0(rico, "includesOrIncluded"),
      "_:record2"
    )
  )

  expect_true(all(expected_archival %in% triples))

  # Verify that documentary resources are distinguished from
  # their digital instantiations. Extraction materialises files;
  # it does not create new intellectual documentary resources.

  expected_instantiations <- c(
    ntriples::n_triple(
      record_set,
      paste0(rico, "hasOrHadDigitalInstantiation"),
      "_:waczFile"
    ),
    ntriples::n_triple(
      "_:record1",
      paste0(rico, "hasOrHadDigitalInstantiation"),
      "_:file1"
    ),
    ntriples::n_triple(
      "_:record2",
      paste0(rico, "hasOrHadDigitalInstantiation"),
      "_:file2"
    )
  )

  for (id in c("_:waczFile", "_:file1", "_:file2")) {
    expected_instantiations <- c(
      expected_instantiations,
      ntriples::n_triple(
        id, "a", paste0(rico, "Instantiation")
      ),
      ntriples::n_triple(
        id, "a", paste0(prov, "Entity")
      )
    )
  }

  expect_true(all(expected_instantiations %in% triples))

  # Verify operational provenance. The extraction activity uses
  # the source package and generates the extracted instantiations.
  # Derivation relates material representations, not Record Sets.

  expected_provenance <- c(
    ntriples::n_triple(
      activity, "a", paste0(prov, "Activity")
    ),
    ntriples::n_triple(
      activity, paste0(prov, "used"), "_:waczFile"
    ),
    ntriples::n_triple(
      activity, paste0(prov, "startedAtTime"), started_at
    ),
    ntriples::n_triple(
      activity, paste0(prov, "endedAtTime"), completed_at
    )
  )

  for (id in c("_:file1", "_:file2")) {
    expected_provenance <- c(
      expected_provenance,
      ntriples::n_triple(
        id, paste0(prov, "wasGeneratedBy"), activity
      ),
      ntriples::n_triple(
        id, paste0(prov, "wasDerivedFrom"), "_:waczFile"
      )
    )
  }

  expect_true(all(expected_provenance %in% triples))

  # Verify the responsible agent, software and explicitly supplied
  # operational context. External identifiers must remain unchanged.

  expected_context <- c(
    ntriples::n_triple(
      curator, "a", paste0(rico, "Agent")
    ),
    ntriples::n_triple(
      curator, "a", paste0(prov, "Agent")
    ),
    ntriples::n_triple(
      activity, paste0(prov, "wasAssociatedWith"), curator
    ),
    ntriples::n_triple(
      activity, paste0(prov, "used"),
      ntriples::iri(storage_id)
    ),
    ntriples::n_triple(
      activity, paste0(prov, "used"),
      ntriples::iri(environment_id)
    ),
    ntriples::n_triple(
      "_:software", "a", paste0(prov, "SoftwareAgent")
    ),
    ntriples::n_triple(
      activity, paste0(prov, "wasAssociatedWith"),
      "_:software"
    )
  )

  expect_true(all(expected_context %in% triples))

  # Verify fixity evidence independently for the source package
  # and each extracted file. Checksums describe byte sequences;
  # they must not replace persistent documentary identifiers.

  paths <- c(source, extracted_files)
  file_nodes <- c("_:waczFile", "_:file1", "_:file2")
  checksum_nodes <- c(
    "_:sourceChecksum", "_:checksum1", "_:checksum2"
  )

  for (i in seq_along(paths)) {
    hash <- digest::digest(
      paths[i],
      algo = "sha256", file = TRUE
    )

    expected_fixity <- c(
      ntriples::n_triple(
        file_nodes[i], paste0(spdx, "checksum"),
        checksum_nodes[i]
      ),
      ntriples::n_triple(
        checksum_nodes[i], "a", paste0(spdx, "Checksum")
      ),
      ntriples::n_triple(
        checksum_nodes[i], paste0(spdx, "algorithm"),
        paste0(spdx, "checksumAlgorithm_sha256")
      ),
      ntriples::n_triple(
        checksum_nodes[i], paste0(spdx, "checksumValue"), hash
      ),
      ntriples::n_triple(
        file_nodes[i], paste0(prov, "atLocation"),
        normalizePath(paths[i], winslash = "/")
      )
    )

    expect_true(all(expected_fixity %in% triples))
  }

  expect_false(any(grepl("urn:sha256:", triples, fixed = TRUE)))
  expect_false(any(grepl("urn:gitless:", triples, fixed = TRUE)))

  # Preserve the original relative paths within the archival package.

  expect_true(
    ntriples::n_triple(
      "_:file1", paste0(dct, "title"), "archive/data.warc.gz"
    ) %in% triples
  )

  expect_true(
    ntriples::n_triple(
      "_:file2", paste0(dct, "title"), "datapackage.json"
    ) %in% triples
  )

  # Reject files outside the declared extraction directory.

  expect_error(
    write_extraction_provenance(
      source = source,
      destination = destination,
      extracted_files = source,
      activity_id = activity_id,
      started_at = started_at,
      completed_at = completed_at
    ),
    "Extracted files must be within destination"
  )

  # Existing provenance must not be silently overwritten.
  # Confirm both the error and the preservation of existing evidence.

  expect_error(
    write_extraction_provenance(
      source = source,
      destination = destination,
      extracted_files = extracted_files,
      activity_id = activity_id,
      started_at = started_at,
      completed_at = completed_at
    ),
    "Extraction provenance already exists"
  )

  expect_identical(
    readLines(provenance_file, encoding = "UTF-8"),
    triples
  )
})


test_that("extraction provenance preserves temporal semantics and unidentified resources", {
  # Exercise three temporal representations:
  # unspecified timezone, explicit UTC and explicit local timezone.
  # All three describe the same underlying instant.

  instant <- as.POSIXct("2026-12-20 12:00:00", tz = "UTC")

  unspecified <- instant
  attr(unspecified, "tzone") <- NULL

  local <- instant
  attr(local, "tzone") <- "Europe/Budapest"

  timestamps <- list(unspecified, instant, local)

  source <- tempfile(fileext = ".wacz")
  writeBin(charToRaw("Example package"), source)

  withr::defer(unlink(source))

  rico <- "https://www.ica.org/standards/RiC/ontology#"
  prov <- "http://www.w3.org/ns/prov#"

  for (started_at in timestamps) {
    # Use a separate destination for each execution so that the
    # overwrite protection does not interfere with temporal testing.

    destination <- tempfile("wacz-")
    dir.create(destination)

    extracted_file <- file.path(destination, "datapackage.json")
    writeBin(charToRaw("{}"), extracted_file)

    completed_at <- started_at + 1

    activity_id <- "urn:example:extraction:2"
    activity <- ntriples::iri(activity_id)

    provenance_file <- write_extraction_provenance(
      source = source,
      destination = destination,
      extracted_files = extracted_file,
      activity_id = activity_id,
      started_at = started_at,
      completed_at = completed_at
    )

    triples <- readLines(provenance_file, encoding = "UTF-8")

    unlink(destination, recursive = TRUE)

    # An unspecified timezone is represented in UTC without
    # changing the underlying instant. Explicit timezones remain
    # unchanged, including their corresponding UTC offsets.

    if (!length(attr(started_at, "tzone"))) {
      attr(started_at, "tzone") <- "UTC"
      attr(completed_at, "tzone") <- "UTC"
    }

    expected_temporal <- c(
      ntriples::n_triple(
        activity, paste0(prov, "startedAtTime"), started_at
      ),
      ntriples::n_triple(
        activity, paste0(prov, "endedAtTime"), completed_at
      )
    )

    expect_true(all(expected_temporal %in% triples))

    # When no documentary identifier is supplied, the extraction
    # still describes the archival aggregation using a blank node.
    # This is description, not persistent identity registration.

    expected_anonymous <- c(
      ntriples::n_triple(
        "_:wacz", "a", paste0(rico, "RecordSet")
      ),
      ntriples::n_triple(
        "_:wacz", paste0(rico, "includesOrIncluded"),
        "_:record1"
      ),
      ntriples::n_triple(
        "_:wacz",
        paste0(rico, "hasOrHadDigitalInstantiation"),
        "_:waczFile"
      )
    )

    expect_true(all(expected_anonymous %in% triples))
  }
})
