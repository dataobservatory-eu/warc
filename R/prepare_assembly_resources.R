#' Prepare Assembly Metadata for WARC Writing
#'
#' Identifies information package assembly metadata and prepares
#' it for inclusion as WARC metadata records.
#'
#' @inheritParams create_inventory
#' @return A data frame describing assembly metadata records.
#' @keywords internal
#' @noRd

prepare_assembly_resources <- function(manifest, identifier) {
  root <- attr(manifest, "collection_root")
  assembly <- file.path(root, "warc_metadata_assembly")

  required <- c("inventory.nt", "description.nt", "provenance.nt")
  optional <- "rights.nt"

  if (!dir.exists(assembly)) {
    stop("Metadata assembly directory does not exist.", call. = FALSE)
  }

  if (!all(file.exists(file.path(assembly, required)))) {
    stop("Incomplete metadata assembly.", call. = FALSE)
  }

  # Include optional rights metadata when available.
  filenames <- c(
    required,
    optional[file.exists(file.path(assembly, optional))]
  )

  # Place provenance last for finalisation during writing.
  filenames <- c(
    setdiff(filenames, "provenance.nt"),
    "provenance.nt"
  )

  resources <- data.frame(
    file = file.path(assembly, filenames),
    target_uri = rep(identifier, length(filenames)),
    media_type = "application/n-triples",
    record_type = "metadata",
    stringsAsFactors = FALSE
  )

  resources$file <- validate_warc_sources(resources)

  resources
}
