#' Materialise extraction provenance
#'
#' Document an extraction activity and the derivation of materialised
#' resources from an archival package. The provenance graph accompanies
#' the extracted resources but is not itself an extracted constituent.
#'
#' @param source Path to the source archival package.
#' @param destination Extraction directory.
#' @param extracted_files Absolute paths to extracted files.
#' @param activity_id IRI identifying the extraction activity.
#' @param started_at,completed_at POSIXct activity timestamps.
#'   Explicit timezones are preserved. When no timezone is
#'   specified, the instant is represented in UTC.
#' @param record_set_id Optional record set IRI.
#' @param record_set_label,record_set_description Optional description.
#' @param storage_id,environment_id,curator_id Optional contextual IRIs.
#'
#' @return Invisibly, the path to the provenance file.
#' @importFrom ntriples iri n_triple n_triples
#' @keywords internal
write_extraction_provenance <- function(
  source,
  destination,
  extracted_files,
  activity_id,
  started_at,
  completed_at,
  record_set_id = NULL,
  record_set_label = NULL,
  record_set_description = NULL,
  storage_id = NULL,
  environment_id = NULL,
  curator_id = NULL
) {
  prov <- "http://www.w3.org/ns/prov#"
  rico <- "https://www.ica.org/standards/RiC/ontology#"
  dct <- "http://purl.org/dc/terms/"
  rdfs <- "http://www.w3.org/2000/01/rdf-schema#"
  spdx <- "http://spdx.org/rdf/terms#"

  # Preserve explicit timezones.
  if (!length(attr(started_at, "tzone")) ||
    !nzchar(attr(started_at, "tzone")[1])) {
    attr(started_at, "tzone") <- "UTC"
  }

  if (!length(attr(completed_at, "tzone")) ||
    !nzchar(attr(completed_at, "tzone")[1])) {
    attr(completed_at, "tzone") <- "UTC"
  }

  source <- normalizePath(source, winslash = "/", mustWork = TRUE)
  destination <- normalizePath(
    destination,
    winslash = "/", mustWork = TRUE
  )

  extracted_files <- normalizePath(
    extracted_files,
    winslash = "/", mustWork = TRUE
  )

  prefix <- paste0(sub("/$", "", destination), "/")

  if (!all(startsWith(extracted_files, prefix))) {
    stop("Extracted files must be within destination.", call. = FALSE)
  }

  relative_paths <- substring(extracted_files, nchar(prefix) + 1L)

  activity_id <- iri(activity_id)
  source_id <- "_:waczFile"

  record_set <- if (is.null(record_set_id)) {
    "_:wacz"
  } else {
    iri(record_set_id)
  }

  # Describe an observed digital instantiation.
  instantiation_triples <- function(id, path, checksum_id) {
    hash <- digest::digest(path, algo = "sha256", file = TRUE)

    c(
      n_triple(id, "a", paste0(rico, "Instantiation")),
      n_triple(id, "a", paste0(prov, "Entity")),
      n_triple(id, paste0(prov, "atLocation"), path),
      n_triple(id, paste0(spdx, "checksum"), checksum_id),
      n_triple(checksum_id, "a", paste0(spdx, "Checksum")),
      n_triple(
        checksum_id, paste0(spdx, "algorithm"),
        paste0(spdx, "checksumAlgorithm_sha256")
      ),
      n_triple(checksum_id, paste0(spdx, "checksumValue"), hash)
    )
  }

  # Describe the WACZ aggregation and extraction activity.
  triples <- c(
    n_triple(record_set, "a", paste0(rico, "RecordSet")),
    n_triple(
      record_set,
      paste0(rico, "hasOrHadDigitalInstantiation"),
      source_id
    ),
    instantiation_triples(source_id, source, "_:sourceChecksum"),
    n_triple(activity_id, "a", paste0(prov, "Activity")),
    n_triple(activity_id, paste0(prov, "used"), source_id),
    n_triple(activity_id, paste0(prov, "startedAtTime"), started_at),
    n_triple(activity_id, paste0(prov, "endedAtTime"), completed_at)
  )

  if (!is.null(record_set_label)) {
    triples <- c(
      triples,
      n_triple(record_set, paste0(rdfs, "label"), record_set_label)
    )
  }

  if (!is.null(record_set_description)) {
    triples <- c(
      triples,
      n_triple(
        record_set, paste0(dct, "description"),
        record_set_description
      )
    )
  }

  # Describe the responsible agent.
  if (!is.null(curator_id)) {
    curator <- iri(curator_id)

    triples <- c(
      triples,
      n_triple(curator, "a", paste0(rico, "Agent")),
      n_triple(curator, "a", paste0(prov, "Agent")),
      n_triple(activity_id, paste0(prov, "wasAssociatedWith"), curator)
    )
  }

  # Describe explicitly identified operational resources.
  for (context_id in list(storage_id, environment_id)) {
    if (!is.null(context_id)) {
      context <- iri(context_id)

      triples <- c(
        triples,
        n_triple(context, "a", paste0(prov, "Entity")),
        n_triple(activity_id, paste0(prov, "used"), context)
      )
    }
  }

  # Describe the extraction software.
  triples <- c(
    triples,
    n_triple("_:software", "a", paste0(prov, "SoftwareAgent")),
    n_triple("_:software", paste0(rdfs, "label"), "warc"),
    n_triple(
      "_:software", paste0(dct, "hasVersion"),
      as.character(utils::packageVersion("warc"))
    ),
    n_triple(
      activity_id, paste0(prov, "wasAssociatedWith"), "_:software"
    )
  )

  # Describe the extracted documentary resources.
  for (i in seq_along(extracted_files)) {
    path <- extracted_files[i]
    relative_path <- relative_paths[i]

    record <- paste0("_:record", i)
    instantiation <- paste0("_:file", i)
    checksum <- paste0("_:checksum", i)

    record_class <- if (
      grepl("\\.warc(\\.gz)?$", relative_path, ignore.case = TRUE)
    ) {
      "RecordSet"
    } else {
      "Record"
    }

    triples <- c(
      triples,
      n_triple(record, "a", paste0(rico, record_class)),
      n_triple(
        record_set, paste0(rico, "includesOrIncluded"), record
      ),
      n_triple(
        record, paste0(rico, "hasOrHadDigitalInstantiation"),
        instantiation
      ),
      instantiation_triples(instantiation, path, checksum),
      n_triple(instantiation, paste0(dct, "title"), relative_path),
      n_triple(
        instantiation, paste0(prov, "wasGeneratedBy"), activity_id
      ),
      n_triple(
        instantiation, paste0(prov, "wasDerivedFrom"), source_id
      )
    )
  }

  # Keep generated provenance separate from extracted constituents.
  provenance_dir <- file.path(destination, ".warc")
  provenance_file <- file.path(provenance_dir, "provenance.nt")

  if (file.exists(provenance_file)) {
    stop("Extraction provenance already exists.", call. = FALSE)
  }

  if (!dir.exists(provenance_dir)) {
    if (!dir.create(provenance_dir)) {
      stop("Cannot create provenance directory.", call. = FALSE)
    }
  }

  writeLines(
    enc2utf8(n_triples(triples)),
    con = provenance_file,
    useBytes = TRUE
  )

  message("Extraction provenance written to: ", provenance_file)

  invisible(provenance_file)
}
