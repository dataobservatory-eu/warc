#' Describe Curatorial Responsibility
#'
#' Describes the curatorial agents and associates them with the
#' information package assembly activity.
#'
#' @param subject The activity identifier.
#' @inheritParams create_provenance
#' @return A character vector of N-Triples statements.
#' @importFrom ntriples iri n_triple n_triples
#' @importFrom utils person
#' @keywords internal
#' @noRd

curator_agent_triples <- function(
  subject,
  curator = NULL
) {
  if (is.null(curator)) {
    return(character())
  }

  if (is.character(curator)) {
    curator <- person(given = curator)
  }

  prov <- "http://www.w3.org/ns/prov#"
  statements <- character()

  for (i in seq_along(curator)) {
    x <- curator[i]
    identifier <- person_identifier(x)

    agent <- if (is.na(identifier)) {
      paste0("_:curator", i)
    } else {
      iri(identifier)
    }

    statements <- c(
      statements,
      person_triples(x, agent),
      n_triple(agent, "a", iri(paste0(prov, "Agent"))),
      n_triple(
        subject,
        iri(paste0(prov, "wasAssociatedWith")),
        agent
      )
    )
  }

  n_triples(statements)
}
