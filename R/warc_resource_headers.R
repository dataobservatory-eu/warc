#' Construct WARC resource record headers
#'
#' Construct the headers of a WARC 1.1 resource record
#' and calculate its block and payload digests.
#'
#' @param block A raw vector containing the resource.
#' @param target_uri The absolute URI of the resource.
#' @param media_type The media type of the resource.
#' @param record_id The technical record identifier,
#'   expressed as an absolute URI without angle brackets.
#' @param record_date The record creation time as POSIXct.
#'
#' @return A named character vector of WARC header fields.
#' @importFrom digest digest
#' @keywords internal
#' @noRd

warc_resource_headers <- function(
  block,
  target_uri,
  media_type,
  record_id,
  record_date
) {
  if (!is.raw(block)) {
    stop("block must be a raw vector.", call. = FALSE)
  }

  for (uri in list(target_uri, record_id)) {
    if (!is.character(uri) ||
      length(uri) != 1L ||
      is.na(uri) ||
      !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", uri) ||
      grepl("[[:space:]<>]", uri)) {
      stop("Expected an absolute URI.", call. = FALSE)
    }
  }

  if (!is.character(media_type) ||
    length(media_type) != 1L ||
    is.na(media_type) ||
    !nzchar(trimws(media_type)) ||
    grepl("[\r\n]", media_type)) {
    stop("Invalid media type.", call. = FALSE)
  }

  if (!inherits(record_date, "POSIXct") ||
    length(record_date) != 1L ||
    !is.finite(as.numeric(record_date))) {
    stop("Invalid record creation time.", call. = FALSE)
  }

  checksum <- paste0(
    "sha256:",
    digest(block, algo = "sha256", serialize = FALSE)
  )

  c(
    "WARC-Type" = "resource",
    "WARC-Record-ID" = paste0("<", record_id, ">"),
    "WARC-Date" = format(
      record_date,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    "WARC-Target-URI" = target_uri,
    "Content-Type" = media_type,
    "WARC-Block-Digest" = checksum,
    "WARC-Payload-Digest" = checksum
  )
}
