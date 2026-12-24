#' Create a Collection Description
#'
#' @param identifier The collection identifier as an absolute IRI.
#' @param title An optional collection title.
#' @param description An optional textual description.
#' @param creator An optional person object containing agents
#'   and their bibliographic roles.
#' @param publisher An optional character string or person object.
#' @param year An optional four-digit publication year.
#' @param manifest An optional reviewed collection manifest.
#' @return A character vector of N-Triples statements.
#' @details
#' Agents without an explicit role supplied through creator
#' receive the MARC creator role (cre). Unidentified agents
#' are represented by blank nodes.
#' @seealso [create_warc_manifest()], [create_inventory()]
#' @examples
#' # Minimal collection description
#' create_description(
#'   identifier = "https://example.org/collection",
#'   title = "Example collection"
#' )
#'
#' # Describe a collection and its bibliographic agents
#' manifest <- create_warc_manifest(
#'   collection_root = warc_example("delini-minimal"),
#'   prefix = "https://example.org/collection/"
#' )
#'
#' description <- create_description(
#'   identifier = "https://example.org/collection",
#'   title = "Example collection",
#'   description = "A curated reference collection.",
#'   creator = person(
#'     given = "Josiah",
#'     family = "Carberry",
#'     role = c("aut", "cur"),
#'     comment = c(ORCID = "0000-0002-1825-0097")
#'   ),
#'   publisher = "Example Press",
#'   year = 2026,
#'   manifest = manifest
#' )
#'
#' cat(description, sep = "\n")
#' @importFrom ntriples iri n_triple n_triples
#' @importFrom utils person
#' @export

create_description <- function(
  identifier,
  title = NULL,
  description = NULL,
  creator = NULL,
  publisher = NULL,
  year = NULL,
  manifest = NULL
) {
  validate_description_parameters(
    identifier = identifier,
    title = title,
    description = description,
    creator = creator,
    publisher = publisher,
    year = year,
    manifest = manifest
  )

  subject <- iri(identifier)

  statements <- n_triple(
    subject, "a", "https://schema.org/Collection"
  )

  fields <- list(
    name = title,
    description = description
  )

  for (field in names(fields)) {
    value <- fields[[field]]

    if (!is.null(value)) {
      statements <- c(
        statements,
        n_triple(
          subject,
          paste0("https://schema.org/", field),
          as.character(value)
        )
      )
    }
  }

  if (!is.null(year)) {
    statements <- c(
      statements,
      n_triple(
        subject,
        "https://schema.org/datePublished",
        sprintf(
          '"%s"^^<http://www.w3.org/2001/XMLSchema#gYear>',
          as.character(year)
        )
      )
    )
  }

  if (!is.null(manifest)) {
    for (id in manifest$identifier) {
      statements <- c(
        statements,
        n_triple(
          subject, "https://schema.org/hasPart", iri(id)
        )
      )
    }
  }

  statements <- c(
    statements,
    description_agent_triples(subject, creator, publisher)
  )

  n_triples(statements)
}
