#' Create Information Package Provenance
#'
#' @param identifier The packaging activity identifier as an absolute IRI.
#'   If NULL, a UUID is allocated.
#' @param started_at The activity start time as a POSIXct value.
#' @param ended_at The optional activity end time as a POSIXct value.
#' @return A character vector of N-Triples statements.
#' @details
#' The activity encompasses information package preparation and creation.
#' The R runtime and warc package versions are observed automatically.
#' An absent end time represents an activity not yet finalised.
#' @examples
#' provenance <- create_provenance()
#' cat(provenance, sep = "\n")
#' @importFrom ntriples iri n_triple n_triples
#' @importFrom uuid UUIDgenerate
#' @export

create_provenance <- function(
  identifier = NULL,
  started_at = Sys.time(),
  ended_at = NULL
) {
  force(started_at)

  if (is.null(identifier)) {
    identifier <- paste0("urn:uuid:", UUIDgenerate())
  }

  validate_provenance_parameters(
    identifier = identifier,
    started_at = started_at,
    ended_at = ended_at
  )

  subject <- iri(identifier)
  prov <- "http://www.w3.org/ns/prov#"

  attr(started_at, "tzone") <- "UTC"

  statements <- c(
    n_triple(subject, "a", paste0(prov, "Activity")),
    n_triple(subject, paste0(prov, "startedAtTime"), started_at)
  )

  if (!is.null(ended_at)) {
    attr(ended_at, "tzone") <- "UTC"

    statements <- c(
      statements,
      n_triple(subject, paste0(prov, "endedAtTime"), ended_at)
    )
  }

  n_triples(c(statements, software_agent_triples(subject)))
}
