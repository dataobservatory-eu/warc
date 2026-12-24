#' Describe a Bibliographic Agent
#'
#' @param x A single person object.
#' @param subject An agent IRI or blank node identifier.
#' @return A character vector of N-Triples statements.
#' @importFrom ntriples n_triple n_triples
#' @keywords internal
#' @noRd

person_triples <- function(x, subject) {
  if (!inherits(x, "person") || length(x) != 1L) {
    stop("A single person object is required.", call. = FALSE)
  }

  agent_name <- format(x, include = c("given", "family"))

  statements <- n_triple(
    subject,
    "https://schema.org/name",
    agent_name
  )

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

  n_triples(statements)
}
