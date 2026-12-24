#' Create a Resource Inventory
#'
#' Create a portable RDF inventory from a reviewed collection manifest.
#'
#' @param manifest A data frame created with [create_warc_manifest()]
#'   or a compatible data frame containing resource identifiers,
#'   relative paths and media types.
#'
#' @return A character vector of RDF statements in N-Triples format.
#'
#' @details
#' Resource identifiers are reused without modification.
#' Within this inventory application profile, `schema:name`
#' represents the collection-relative file path, and
#' `schema:encodingFormat` represents the media type.
#'
#' Absolute storage paths and filename extensions are not serialised.
#' The function does not allocate identifiers, read file contents
#' or write files.
#'
#' @seealso [create_warc_manifest()], [guess_media_type()]
#'
#' @examples
#' manifest <- create_warc_manifest(
#'   collection_root = warc_example("delini-minimal"),
#'   prefix = "https://demo.reprex.nl/collections/delini-minimal/"
#' )
#'
#' create_inventory(manifest)
#'
#' @importFrom ntriples iri n_triple n_triples
#' @export

create_inventory <- function(manifest) {
  validate_inventory_manifest(manifest)

  statements <- lapply(seq_len(nrow(manifest)), function(i) {
    subject <- iri(manifest$identifier[i])

    c(
      n_triple(
        subject,
        iri("https://schema.org/name"),
        manifest$rel_path[i]
      ),
      n_triple(
        subject,
        iri("https://schema.org/encodingFormat"),
        manifest$media_type[i]
      )
    )
  })

  n_triples(unlist(statements, use.names = FALSE))
}
