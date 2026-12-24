#' Initialise Information Package Assembly
#'
#' @inheritParams create_inventory
#' @param inventory A character vector of inventory N-Triples.
#' @param started_at The observed assembly start time.
#' @return Invisibly, the absolute assembly directory path.
#' @importFrom uuid UUIDgenerate
#' @keywords internal
#' @noRd

initialise_metadata_assembly <- function(
  manifest,
  inventory,
  identifier = NULL,
  title = NULL,
  description = "A WARC archive",
  curator = NULL,
  held_by = NULL,
  started_at = Sys.time()
) {
  force(started_at)

  root <- attr(manifest, "collection_root")

  if (is.null(root) || !dir.exists(root)) {
    stop("A valid collection root is required to save metadata.",
      call. = FALSE
    )
  }

  assembly <- file.path(root, "warc_metadata_assembly")

  inventory_file <- file.path(assembly, "inventory.nt")
  description_file <- file.path(assembly, "description.nt")
  provenance_file <- file.path(assembly, "provenance.nt")

  if (file.exists(description_file) ||
    file.exists(provenance_file) ||
    file.exists(inventory_file)) {
    stop("An existing metadata assembly must be continued explicitly.",
      call. = FALSE
    )
  }

  if (is.null(identifier)) {
    identifier <- paste0("urn:uuid:", UUIDgenerate())
  }

  if (is.null(title)) {
    title <- paste(identifier, "archive")
  }

  descriptive_metadata <- create_description(
    identifier = identifier,
    title = title,
    description = description,
    manifest = manifest,
    curator = curator,
    held_by = held_by
  )

  provenance <- create_provenance(
    started_at = started_at,
    curator = curator
  )

  if (!dir.exists(assembly)) {
    if (!dir.create(assembly)) {
      stop("Cannot create the metadata assembly directory.",
        call. = FALSE
      )
    }
  }

  writeLines(enc2utf8(inventory), inventory_file, useBytes = TRUE)
  writeLines(enc2utf8(descriptive_metadata), description_file,
    useBytes = TRUE
  )
  writeLines(enc2utf8(provenance), provenance_file, useBytes = TRUE)

  invisible(normalizePath(assembly, winslash = "/", mustWork = TRUE))
}
