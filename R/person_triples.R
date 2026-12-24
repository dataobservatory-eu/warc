#' Describe a Bibliographic Agent
#'
#' @param x A single person object.
#' @param subject An agent IRI or blank node identifier.
#' @return A character vector of N-Triples statements.
#' @details
#' ORCID identifies persons and ROR identifies organisations.
#' Otherwise, following R bibliographic conventions, agents
#' with a given name but no family name are treated as
#' organisations.
#' @importFrom ntriples n_triple n_triples
#' @keywords internal
#' @noRd

person_triples <- function(x, subject) {
  if (!inherits(x, "person") || length(x) != 1L) {
    stop("A single person object is required.", call. = FALSE)
  }

  identifier <- person_identifier(x)
  agent_name <- format(x, include = c("given", "family"))

  agent_type <- if (!is.na(identifier) &&
    startsWith(identifier, "https://orcid.org/")) {
    "Person"
  } else if (!is.na(identifier) &&
    startsWith(identifier, "https://ror.org/")) {
    "Organization"
  } else if (length(x$given) && !length(x$family)) {
    "Organization"
  } else {
    "Person"
  }

  statements <- c(
    n_triple(
      subject, "a",
      paste0("https://schema.org/", agent_type)
    ),
    n_triple(
      subject, "https://schema.org/name", agent_name
    )
  )

  if (agent_type == "Person") {
    if (length(x$given)) {
      statements <- c(
        statements,
        n_triple(
          subject,
          "https://schema.org/givenName",
          paste(x$given, collapse = " ")
        )
      )
    }

    if (length(x$family)) {
      statements <- c(
        statements,
        n_triple(
          subject,
          "https://schema.org/familyName",
          paste(x$family, collapse = " ")
        )
      )
    }
  }

  n_triples(statements)
}
