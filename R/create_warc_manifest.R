#' Create a WARC Resource Manifest
#'
#' Create an editable inventory of resources arranged in a curated
#' collection directory.
#'
#' @param collection_root Path to the curated collection directory.
#'   Absolute and relative paths are accepted.
#' @param prefix Optional URI prefix appended to relative file paths.
#' @param namespace Optional URI namespace for manually assigned
#'   local identifiers.
#' @param uuid Logical. Generate UUID URNs for the resources?
#'
#' @details
#' The manifest separates the curatorial arrangement of resources,
#' inferred media types and resource identification from their
#' subsequent archival packaging.
#'
#' By default, resource identifiers remain unassigned. Existing
#' identifiers should be reused whenever possible. Path-based,
#' namespace-based and UUID-based identification are supported
#' as mutually exclusive preparation strategies.
#'
#' For a discussion of identification strategies, collection
#' arrangement and manifest review, see
#' \code{vignette("manifest", package = "warc")}.
#'
#' The root-level `warc_metadata_assembly/` directory is reserved
#' for information package assembly metadata. Its contents are
#' excluded from the resource manifest and are packaged separately
#' as metadata records by [write_warc()].
#'
#' @seealso
#' [guess_media_type()], [warc_example()]
#'
#' @return A data frame with relative paths, file extensions,
#'   inferred media types and resource identifiers.
#'   The collection root and relative root are retained as attributes.
#'
#' @importFrom tools file_ext
#' @importFrom uuid UUIDgenerate
#' @export
create_warc_manifest <- function(
  collection_root = ".",
  prefix = NULL,
  namespace = NULL,
  uuid = FALSE
) {
  validate_manifest_parameters(
    collection_root = collection_root,
    prefix = prefix,
    namespace = namespace,
    uuid = uuid
  )

  collection_root <- normalizePath(
    collection_root,
    winslash = "/",
    mustWork = TRUE
  )

  rel_root <- basename(collection_root)

  rel_path <- list.files(
    path = collection_root,
    recursive = TRUE,
    all.files = TRUE,
    full.names = FALSE,
    no.. = TRUE
  )

  rel_path <- rel_path[
    !grepl("^warc_metadata_assembly(/|$)", rel_path)
  ]

  if (!length(rel_path)) {
    stop("The collection directory contains no files.",
      call. = FALSE
    )
  }

  identifier <- rep(NA_character_, length(rel_path))

  if (!is.null(prefix)) {
    identifier <- paste0(prefix, rel_path)
  } else if (uuid) {
    identifier <- paste0(
      "urn:uuid:",
      UUIDgenerate(n = length(rel_path))
    )
  }

  manifest <- data.frame(
    rel_path = rel_path,
    extension = tolower(file_ext(rel_path)),
    media_type = guess_media_type(rel_path),
    identifier = identifier,
    stringsAsFactors = FALSE
  )

  attr(manifest, "collection_root") <- collection_root
  attr(manifest, "rel_root") <- rel_root
  attr(manifest, "namespace") <- namespace

  message("Collection root: ", collection_root)
  message("Relative root: ", rel_root)

  if (anyNA(identifier)) {
    message(
      "Supply resource identifiers before writing the WARC archive."
    )
  }

  manifest
}
