#' Describe an archival extraction activity
#'
#' Document an extraction activity, its temporal boundaries,
#' responsible agents, software and operational context.
#'
#' @param activity_id IRI identifying the extraction activity.
#' @param source_id IRI or blank node identifying the source.
#' @param started_at,completed_at POSIXct activity timestamps.
#'   Explicit timezones are preserved; unspecified timezones
#'   are represented in UTC.
#' @param storage_id,environment_id,curator_id Optional contextual IRIs.
#'
#' @return A character vector of RDF N-Triples.
#' @importFrom ntriples iri n_triple n_triples
#' @keywords internal
#' @noRd

warc_activity_triples <- function(
  activity_id,
  source_id,
  started_at,
  completed_at,
  storage_id = NULL,
  environment_id = NULL,
  curator_id = NULL
) {
  prov <- "http://www.w3.org/ns/prov#"
  rico <- "https://www.ica.org/standards/RiC/ontology#"
  rdfs <- "http://www.w3.org/2000/01/rdf-schema#"
  dct <- "http://purl.org/dc/terms/"

  if (!length(attr(started_at, "tzone")) ||
    !nzchar(attr(started_at, "tzone")[1])) {
    attr(started_at, "tzone") <- "UTC"
  }

  if (!length(attr(completed_at, "tzone")) ||
    !nzchar(attr(completed_at, "tzone")[1])) {
    attr(completed_at, "tzone") <- "UTC"
  }

  activity_id <- iri(activity_id)

  triples <- c(
    n_triple(activity_id, "a", paste0(prov, "Activity")),
    n_triple(activity_id, paste0(prov, "used"), source_id),
    n_triple(activity_id, paste0(prov, "startedAtTime"), started_at),
    n_triple(activity_id, paste0(prov, "endedAtTime"), completed_at)
  )

  if (!is.null(curator_id)) {
    curator <- iri(curator_id)

    triples <- c(
      triples,
      n_triple(curator, "a", paste0(rico, "Agent")),
      n_triple(curator, "a", paste0(prov, "Agent")),
      n_triple(
        activity_id, paste0(prov, "wasAssociatedWith"), curator
      )
    )
  }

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

  n_triples(triples)
}
