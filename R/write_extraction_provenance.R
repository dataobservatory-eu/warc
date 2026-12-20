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

  # Assign UTC only when the timestamp has no explicit timezone.
  # Preserve explicitly supplied timezones and the original instant.

  if (!length(attr(started_at, "tzone")) ||
    !nzchar(attr(started_at, "tzone")[1])) {
    attr(started_at, "tzone") <- "UTC"
  }

  if (!length(attr(completed_at, "tzone")) ||
    !nzchar(attr(completed_at, "tzone")[1])) {
    attr(completed_at, "tzone") <- "UTC"
  }

  # Identify the source independently of its filesystem location.
  source_hash <- digest::digest(
    source,
    algo = "sha256", file = TRUE
  )

  source_id <- iri(paste0("urn:sha256:", source_hash))
  activity_id <- iri(activity_id)

  # Document the extraction activity and its source.
  triples <- c(
    n_triple(source_id, "a", paste0(prov, "Entity")),
    n_triple(
      source_id, paste0(prov, "atLocation"),
      normalizePath(source, winslash = "/")
    ),
    n_triple(activity_id, "a", paste0(prov, "Activity")),
    n_triple(activity_id, paste0(prov, "used"), source_id),
    n_triple(activity_id, paste0(prov, "startedAtTime"), started_at),
    n_triple(activity_id, paste0(prov, "endedAtTime"), completed_at)
  )

  # Associate the responsible agent, when explicitly identified.
  if (!is.null(curator_id)) {
    triples <- c(
      triples,
      n_triple(
        activity_id, paste0(prov, "wasAssociatedWith"),
        iri(curator_id)
      )
    )
  }

  # Describe the optional documentary aggregation.
  if (!is.null(record_set_id)) {
    record_set_id <- iri(record_set_id)

    triples <- c(
      triples,
      n_triple(record_set_id, "a", paste0(rico, "RecordSet"))
    )

    if (!is.null(record_set_label)) {
      triples <- c(
        triples,
        n_triple(
          record_set_id, paste0(rdfs, "label"),
          record_set_label
        )
      )
    }

    if (!is.null(record_set_description)) {
      triples <- c(
        triples,
        n_triple(
          record_set_id, paste0(dct, "description"),
          record_set_description
        )
      )
    }
  }

  # Identify each materialisation separately, even when two files
  # contain identical bytes.
  for (i in seq_along(extracted_files)) {
    path <- extracted_files[i]

    resource_id <- iri(paste0(
      as.character(activity_id), ":resource:", i
    ))

    resource_hash <- digest::digest(
      path,
      algo = "sha256", file = TRUE
    )

    triples <- c(
      triples,
      n_triple(resource_id, "a", paste0(prov, "Entity")),
      n_triple(
        resource_id, paste0(prov, "wasGeneratedBy"),
        activity_id
      ),
      n_triple(
        resource_id, paste0(prov, "wasDerivedFrom"),
        source_id
      ),
      n_triple(
        resource_id, paste0(dct, "identifier"),
        paste0("sha256:", resource_hash)
      ),
      n_triple(
        resource_id, paste0(prov, "atLocation"),
        normalizePath(path, winslash = "/")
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
