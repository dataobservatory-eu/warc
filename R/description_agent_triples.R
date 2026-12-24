#' Describe Collection Agents and Their Roles
#'
#' @param subject The collection identifier.
#' @param creator A person object or NULL.
#' @param publisher A person object, character string or NULL.
#' @return A character vector of N-Triples statements.
#' @importFrom ntriples iri n_triples
#' @importFrom utils person
#' @keywords internal
#' @noRd

description_agent_triples <- function(
  subject,
  creator = NULL,
  publisher = NULL
) {
  statements <- character()
  agent_index <- 0L
  role_index <- 0L

  if (is.character(publisher)) {
    publisher <- person(given = publisher)
  }

  groups <- list(cre = creator, pbl = publisher)

  for (default_role in names(groups)) {
    agents <- groups[[default_role]]

    if (is.null(agents)) {
      next
    }

    if (!inherits(agents, "person")) {
      stop("A person object is required.", call. = FALSE)
    }

    for (i in seq_along(agents)) {
      x <- agents[i]
      agent_index <- agent_index + 1L
      identifier <- person_identifier(x)

      agent <- if (is.na(identifier)) {
        paste0("_:agent", agent_index)
      } else {
        iri(identifier)
      }

      statements <- c(
        statements,
        person_triples(x, agent)
      )

      roles <- x$role

      if (!length(roles) || default_role == "pbl") {
        roles <- default_role
      }

      for (role in unique(roles)) {
        role_index <- role_index + 1L

        statements <- c(
          statements,
          person_role_triples(
            subject,
            agent,
            role,
            paste0("_:role", role_index)
          )
        )
      }
    }
  }

  n_triples(statements)
}
