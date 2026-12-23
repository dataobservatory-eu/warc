#' Assign technical WARC record identifiers
#'
#' Preserve supplied WARC record identifiers and generate
#' UUID-based URIs for records without identifiers.
#'
#' This function assigns technical record identifiers,
#' not persistent identifiers for documentary resources.
#'
#' @param manifest A prepared WARC resource manifest.
#'
#' @return A data.frame with populated record_id values.
#' @importFrom uuid UUIDgenerate
#' @keywords internal
#' @noRd

assign_warc_record_ids <- function(manifest) {
  ids <- manifest$record_id
  missing <- is.na(ids)

  if (any(missing)) {
    ids[missing] <- paste0(
      "urn:uuid:",
      UUIDgenerate(n = sum(missing))
    )
  }

  if (any(!grepl("^[A-Za-z][A-Za-z0-9+.-]*:", ids)) ||
    any(grepl("[[:space:]<>]", ids))) {
    stop("Invalid WARC record identifier.", call. = FALSE)
  }

  if (anyDuplicated(ids)) {
    stop("Duplicate WARC record identifiers.", call. = FALSE)
  }

  manifest$record_id <- ids
  manifest
}
