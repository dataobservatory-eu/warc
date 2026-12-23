#' Construct WARC resource record headers
#'
#' Construct the headers of a WARC 1.1 resource record
#' using the common record header constructor.
#'
#' For an unsegmented resource record, the content block
#' and payload are identical and share the same digest.
#'
#' @param block A raw vector containing the resource.
#' @param target_uri The absolute URI of the resource.
#' @param media_type The media type of the resource.
#' @param record_id The technical record identifier,
#'   expressed as an absolute URI without angle brackets.
#' @param record_date The record creation time as POSIXct.
#'
#' @return A named character vector of WARC header fields,
#'   excluding Content-Length, which is calculated during
#'   record serialisation.
#' @keywords internal
#' @noRd

create_resource_headers <- function(
  block,
  target_uri,
  media_type,
  record_id,
  record_date
) {
  if (!is.character(target_uri) ||
    length(target_uri) != 1L ||
    is.na(target_uri) ||
    !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", target_uri) ||
    grepl("[[:space:]<>]", target_uri)) {
    stop("Expected an absolute target URI.", call. = FALSE)
  }

  if (!is.character(media_type) ||
    length(media_type) != 1L ||
    is.na(media_type) ||
    !nzchar(trimws(media_type)) ||
    grepl("[\r\n]", media_type)) {
    stop("Invalid media type.", call. = FALSE)
  }

  headers <- create_record_headers(
    block = block,
    record_type = "resource",
    record_id = record_id,
    record_date = record_date
  )

  c(
    headers,
    "WARC-Target-URI" = target_uri,
    "Content-Type" = media_type,
    "WARC-Payload-Digest" =
      headers[["WARC-Block-Digest"]]
  )
}
