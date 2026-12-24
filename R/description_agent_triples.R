#' Describe Collection Agents and Their Roles
#'
#' @param subject The collection identifier.
#' @param creator A person object or NULL.
#' @param publisher A person object, character string or NULL.
#' @param curator A person object, character string or NULL.
#' @param held_by A person object, character string or NULL.
#' @return A character vector of N-Triples statements.
#' @importFrom ntriples iri n_triple n_triples
#' @importFrom utils person
#' @keywords internal
#' @noRd

description_agent_triples <- function(
  subject,
  creator = NULL,
  publisher = NULL,
  curator = NULL,
  held_by = NULL
) {
  statements <- character()
  agent_index <- 0L
  role_index <- 0L

  if (is.character(publisher)) {
    publisher <- person(given = publisher)
  }

  if (is.character(curator)) {
    curator <- person(given = curator)
  }

  if (is.character(held_by)) {
    held_by <- person(given = held_by)
  }

  groups <- list(
    cre = creator,
    pbl = publisher,
    cur = curator,
    holder = held_by
  )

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

      if (default_role == "holder") {
        statements <- c(
          statements,
          n_triple(
            subject,
            iri(paste0(
              "https://www.ica.org/standards/RiC/ontology#",
              "hasOrHadHolder"
            )),
            agent
          )
        )

        next
      }

      roles <- x$role

      if (!length(roles) || default_role %in% c("pbl", "cur")) {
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
