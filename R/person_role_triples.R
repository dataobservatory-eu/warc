#' Create a Qualified Bibliographic Agent Relationship
#'
#' @param subject The identifier of the described resource.
#' @param agent An agent IRI or blank node identifier.
#' @param role A single MARC relator code.
#' @param role_node An IRI or blank node identifier for the role.
#' @return A character vector of N-Triples statements.
#' @importFrom ntriples n_triple n_triples
#' @keywords internal
#' @noRd

person_role_triples <- function(
  subject,
  agent,
  role,
  role_node
) {
  if (!is.character(role) ||
    length(role) != 1L ||
    is.na(role) ||
    !grepl("^[a-z]{3}$", role)) {
    stop("A single MARC relator code is required.", call. = FALSE)
  }

  predicate <- person_role_predicate(role)
  role_iri <- paste0(
    "http://id.loc.gov/vocabulary/relators/", role
  )

  n_triples(c(
    n_triple(subject, predicate, role_node),
    n_triple(role_node, "a", "https://schema.org/Role"),
    n_triple(role_node, predicate, agent),
    n_triple(role_node, "https://schema.org/roleName", role_iri)
  ))
}
