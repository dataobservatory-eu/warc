#' Prepare a WARC writing manifest
#'
#' Validate the structure of a resource manifest and
#' initialise optional record information.
#'
#' @param resources A data.frame describing local resources
#'   and associated metadata to be packaged.
#'
#' @return A data.frame containing the required and optional
#'   WARC manifest columns.
#' @keywords internal
#' @noRd

prepare_warc_manifest <- function(resources) {
  required <- c("file", "target_uri", "media_type")

  if (!is.data.frame(resources) ||
    !nrow(resources) ||
    anyDuplicated(names(resources)) ||
    !all(required %in% names(resources))) {
    stop("Invalid WARC resource manifest.", call. = FALSE)
  }

  for (field in required) {
    values <- resources[[field]]

    if (!is.character(values) ||
      anyNA(values) ||
      any(!nzchar(trimws(values)))) {
      stop("Invalid manifest column: ", field, call. = FALSE)
    }
  }

  if (!"record_type" %in% names(resources)) {
    resources$record_type <- "resource"
  }

  if (!is.character(resources$record_type) ||
    anyNA(resources$record_type) ||
    any(!resources$record_type %in% c("resource", "metadata"))) {
    stop("Unsupported manifest record type.", call. = FALSE)
  }

  for (field in c("record_id", "refers_to")) {
    if (!field %in% names(resources)) {
      resources[[field]] <- NA_character_
    }

    if (!is.character(resources[[field]])) {
      stop("Invalid manifest column: ", field, call. = FALSE)
    }
  }

  resources
}
