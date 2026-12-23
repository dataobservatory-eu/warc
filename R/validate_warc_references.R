#' Validate WARC record references
#'
#' Validate technical record references in a prepared
#' WARC manifest. References may identify records within
#' the current archive or in external archives.
#'
#' @param manifest A prepared WARC resource manifest
#'   with assigned technical record identifiers.
#'
#' @return Invisibly, TRUE if validation succeeds.
#' @keywords internal
#' @noRd

validate_warc_references <- function(manifest) {
  references <- manifest$refers_to
  present <- !is.na(references)

  if (any(present & manifest$record_type != "metadata")) {
    stop(
      "Only metadata records may declare references.",
      call. = FALSE
    )
  }

  ids <- references[present]

  if (any(!grepl("^[A-Za-z][A-Za-z0-9+.-]*:", ids)) ||
    any(grepl("[[:space:]<>]", ids))) {
    stop("Invalid WARC record reference.", call. = FALSE)
  }

  if (any(ids == manifest$record_id[present])) {
    stop("WARC records must not refer to themselves.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
