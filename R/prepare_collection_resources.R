#' Prepare Collection Resources for WARC Writing
#'
#' Resolves collection-relative paths and translates reviewed resource
#' identifiers into WARC target URIs.
#'
#' @inheritParams create_inventory
#' @return A data frame describing resources for WARC writing.
#' @keywords internal
#' @noRd

prepare_collection_resources <- function(manifest) {
  validate_inventory_manifest(manifest)

  root <- attr(manifest, "collection_root")

  if (!is.character(root) ||
    length(root) != 1L ||
    is.na(root) ||
    !dir.exists(root)) {
    stop("A valid collection root is required.", call. = FALSE)
  }

  # Prevent paths outside the collection and reserved metadata paths.
  if (any(grepl(
    "^/|:|\\\\|(^|/)\\.\\.?(/|$)|^warc_metadata_assembly(/|$)",
    manifest$rel_path
  ))) {
    stop("Invalid collection-relative resource path.", call. = FALSE)
  }

  resources <- data.frame(
    file = file.path(root, manifest$rel_path),
    target_uri = manifest$identifier,
    media_type = manifest$media_type,
    record_type = "resource",
    stringsAsFactors = FALSE
  )

  resources$file <- validate_warc_sources(resources)

  resources
}
