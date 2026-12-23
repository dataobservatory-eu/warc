#' Construct WARC metadata record headers
#'
#' Construct the headers of a WARC 1.1 metadata record
#' describing a resource or an associated WARC record.
#'
#' @param block A raw vector containing the metadata.
#' @param target_uri The absolute URI of the described resource.
#' @param media_type The media type of the metadata.
#' @param record_id The technical metadata record identifier
#'   as an absolute URI without angle brackets.
#' @param record_date The record creation time as POSIXct.
#' @param refers_to Optional absolute URI identifying the
#'   WARC record described by this metadata.
#'
#' @return A named character vector of WARC header fields.
#' @keywords internal
#' @noRd

create_metadata_headers <- function(
  block,
  target_uri,
  media_type,
  record_id,
  record_date,
  refers_to = NULL
) {
  headers <- create_resource_headers(
    block = block,
    target_uri = target_uri,
    media_type = media_type,
    record_id = record_id,
    record_date = record_date
  )

  headers[["WARC-Type"]] <- "metadata"

  headers <- headers[
    names(headers) != "WARC-Payload-Digest"
  ]

  if (!is.null(refers_to)) {
    if (!is.character(refers_to) ||
      length(refers_to) != 1L ||
      is.na(refers_to) ||
      !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", refers_to) ||
      grepl("[[:space:]<>]", refers_to)) {
      stop("Expected an absolute reference URI.",
        call. = FALSE
      )
    }

    headers <- c(
      headers,
      "WARC-Refers-To" = paste0("<", refers_to, ">")
    )
  }

  headers
}
