#' Describe an archived web resource
#'
#' Describe a captured resource state using a Memento-compatible
#' application profile of RiC-O and PROV-O.
#'
#' @param record A blank node or IRI identifying the captured state.
#' @param instantiation A blank node or IRI identifying the
#'   recovered digital instantiation.
#' @param record_id The original WARC record identifier.
#' @param target_uri The original WARC target URI.
#' @param source_id A blank node or IRI identifying the source
#'   WARC instantiation.
#'
#' @return A character vector of N-Triples statements.
#'
#' @importFrom ntriples iri n_triple n_triples
#' @keywords internal
#' @noRd

warc_resource_triples <- function(
  record,
  instantiation,
  record_id,
  target_uri,
  source_id
) {
  rico <- "https://www.ica.org/standards/RiC/ontology#"
  prov <- "http://www.w3.org/ns/prov#"

  triples <- c(
    n_triple(record, "a", paste0(rico, "Record")),
    n_triple(record, "a", paste0(prov, "Entity")),
    n_triple(
      record,
      paste0(rico, "hasOrHadDigitalInstantiation"),
      instantiation
    ),
    n_triple(instantiation, "a", paste0(rico, "Instantiation")),
    n_triple(instantiation, "a", paste0(prov, "Entity"))
  )

  # Preserve the identity of the original web resource.

  if (!is.na(target_uri) && nzchar(target_uri)) {
    target <- iri(sub("^<(.*)>$", "\\1", target_uri))

    triples <- c(
      triples,
      n_triple(record, paste0(prov, "specializationOf"), target)
    )
  }

  # Preserve the original technical WARC record identifier.

  if (!is.na(record_id) && nzchar(record_id)) {
    archived_record <- iri(sub("^<(.*)>$", "\\1", record_id))

    triples <- c(
      triples,
      n_triple(archived_record, "a", paste0(prov, "Entity")),
      n_triple(
        archived_record,
        paste0("http://purl.org/dc/terms/", "isPartOf"),
        source_id
      ),
      n_triple(
        instantiation,
        paste0(prov, "wasDerivedFrom"),
        archived_record
      )
    )
  } else {
    triples <- c(
      triples,
      n_triple(
        instantiation,
        paste0(prov, "wasDerivedFrom"),
        source_id
      )
    )
  }

  n_triples(triples)
}
