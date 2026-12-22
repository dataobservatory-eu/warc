#' Materialise WARC content recovery provenance
#'
#' Document recovered resource states, their digital instantiations
#' and the activity that materialised them.
#'
#' @param source Path to the source WARC file.
#' @param destination Content recovery directory.
#' @param resources Recovery inventory from extract_warc_content().
#' @param activity_id IRI identifying the recovery activity.
#' @param started_at,completed_at POSIXct activity timestamps.
#' @param record_set_id Optional IRI identifying the WARC record set.
#' @param storage_id,environment_id,curator_id Optional contextual IRIs.
#'
#' @return Invisibly, the path to the provenance file.
#' @importFrom ntriples iri n_triple n_triples
#' @keywords internal
#' @noRd

write_warc_content_provenance <- function(
    source,
    destination,
    resources,
    activity_id,
    started_at,
    completed_at,
    record_set_id = NULL,
    storage_id = NULL,
    environment_id = NULL,
    curator_id = NULL
) {
  rico <- "https://www.ica.org/standards/RiC/ontology#"
  prov <- "http://www.w3.org/ns/prov#"
  dct <- "http://purl.org/dc/terms/"

  source <- normalizePath(source, winslash = "/", mustWork = TRUE)
  destination <- normalizePath(
    destination, winslash = "/", mustWork = TRUE
  )

  paths <- normalizePath(
    resources$path, winslash = "/", mustWork = TRUE
  )

  prefix <- paste0(sub("/$", "", destination), "/")

  if (!all(startsWith(paths, prefix))) {
    stop("Recovered files must be within destination.", call. = FALSE)
  }

  activity_id <- iri(activity_id)
  source_id <- "_:warcFile"

  record_set <- if (is.null(record_set_id)) {
    "_:warc"
  } else {
    iri(record_set_id)
  }

  triples <- c(
    n_triple(record_set, "a", paste0(rico, "RecordSet")),
    n_triple(
      record_set,
      paste0(rico, "hasOrHadDigitalInstantiation"),
      source_id
    ),
    warc_instantiation_triples(
      source_id, source, "_:sourceChecksum"
    ),
    warc_activity_triples(
      activity_id = activity_id,
      source_id = source_id,
      started_at = started_at,
      completed_at = completed_at,
      storage_id = storage_id,
      environment_id = environment_id,
      curator_id = curator_id
    )
  )

  # Describe each materialised file once.
  unique_paths <- unique(paths)

  for (i in seq_along(unique_paths)) {
    instantiation <- paste0("_:file", i)
    checksum <- paste0("_:checksum", i)
    path <- unique_paths[i]

    triples <- c(
      triples,
      warc_instantiation_triples(instantiation, path, checksum),
      n_triple(
        instantiation,
        paste0(dct, "title"),
        substring(path, nchar(prefix) + 1L)
      ),
      n_triple(
        instantiation,
        paste0(prov, "wasGeneratedBy"),
        activity_id
      )
    )
  }

  # Preserve individual capture observations.
  for (i in seq_len(nrow(resources))) {
    record <- paste0("_:record", i)
    instantiation <- paste0("_:file", match(paths[i], unique_paths))

    triples <- c(
      triples,
      warc_resource_triples(
        record = record,
        instantiation = instantiation,
        record_id = resources$record_id[i],
        target_uri = resources$target_uri[i],
        source_id = source_id
      )
    )
  }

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

  invisible(provenance_file)
}
