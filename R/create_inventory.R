#' Create a Resource Inventory
#'
#' Create a portable RDF inventory from a reviewed collection manifest.
#'
#' @param manifest A data frame created with [create_warc_manifest()]
#'   or a compatible data frame containing resource identifiers,
#'   relative paths and media types.
#' @param identifier An optional collection identifier as an absolute
#'   IRI. A UUID URN is allocated for a new assembly if omitted.
#' @param title An optional collection title. Defaults to the
#'   collection identifier followed by " archive".
#' @param description A textual description of the collection.
#' @param curator An optional agent responsible for collection assembly.
#' @param held_by An optional agent holding the collection.
#' @param save Logical. Save the inventory and initialise the
#'   information package assembly metadata?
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
#' or write files. When `save = TRUE`, the inventory is saved in th
#' e reserved `warc_metadata_assembly/` directory within the
#' collection root. Collection description and provenance metadata
#' are initialised if they do not already exist.
#'
#' When `save = FALSE`, only the inventory statements are returned
#' and no files are created.
#'
#' @seealso [create_warc_manifest()], [guess_media_type()]
#'
#' @examples
#' # Create an inventory without writing metadata files
#' manifest <- create_warc_manifest(
#'   collection_root = warc_example("delini-minimal"),
#'   prefix = "https://demo.reprex.nl/collections/delini-minimal/"
#' )
#'
#' create_inventory(manifest, save = FALSE)
#'
#' # Initialise information package assembly
#' root <- tempfile("collection-")
#' dir.create(root)
#'
#' file.copy(
#'   from = list.files(
#'     warc_example("delini-minimal"),
#'     full.names = TRUE
#'   ),
#'   to = root,
#'   recursive = TRUE
#' )
#'
#' manifest <- create_warc_manifest(
#'   collection_root = root,
#'   prefix = "https://example.org/collection/"
#' )
#'
#' inventory <- create_inventory(
#'   manifest = manifest,
#'   identifier = "https://example.org/collection",
#'   title = "Example reference collection",
#'   description = "A collection prepared for archival packaging.",
#'   curator = utils::person(
#'     given = "Josiah",
#'     family = "Carberry",
#'     role = "cur",
#'     comment = c(ORCID = "0000-0002-1825-0097")
#'   ),
#'   held_by = "Example Archive",
#'   save = TRUE
#' )
#'
#' list.files(file.path(root, "warc_metadata_assembly"))
#'
#' unlink(root, recursive = TRUE)
#'
#' @importFrom ntriples iri n_triple n_triples
#' @export

create_inventory <- function(
  manifest,
  identifier = NULL,
  title = NULL,
  description = "A WARC archive",
  curator = NULL,
  held_by = NULL,
  save = TRUE
) {
  started_at <- Sys.time()

  validate_inventory_manifest(manifest)

  if (!is.logical(save) ||
    length(save) != 1L ||
    is.na(save)) {
    stop("Save must be TRUE or FALSE.", call. = FALSE)
  }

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

  inventory <- n_triples(unlist(statements, use.names = FALSE))

  if (save) {
    initialise_metadata_assembly(
      manifest = manifest,
      inventory = inventory,
      identifier = identifier,
      title = title,
      description = description,
      curator = curator,
      held_by = held_by,
      started_at = started_at
    )
  }

  inventory
}
