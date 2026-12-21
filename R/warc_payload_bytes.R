#' Identify the payload bytes of a WARC record
#'
#' Identify the byte sequence suitable for payload fixity
#' verification without modifying the archived content.
#'
#' @param headers A named character vector of WARC header fields.
#' @param block A raw vector containing the WARC content block.
#'
#' @return A raw vector containing the payload, or NULL if
#'   payload interpretation is unsupported.
#'
#' @details
#'   Supports directly archived resources and HTTP responses
#'   without transfer encoding. Segmented and truncated records
#'   are not supported. Revisit resolution is not performed.
#'   Related helper: `verify_warc_digest()`
#' @keywords internal
#' @noRd

warc_payload_bytes <- function(headers, block) {
  record_type <- warc_header_value(headers, "WARC-Type")

  unsupported_fields <- c(
    "WARC-Segment-Number",
    "WARC-Segment-Origin-ID",
    "WARC-Segment-Total-Length",
    "WARC-Truncated"
  )

  if (any(tolower(names(headers)) %in%
    tolower(unsupported_fields))) {
    return(NULL)
  }

  if (is.na(record_type)) {
    return(NULL)
  }

  if (record_type == "resource") {
    return(block)
  }

  if (record_type != "response") {
    return(NULL)
  }

  content_type <- warc_header_value(headers, "Content-Type")

  if (is.na(content_type) ||
    !grepl("^application/http($|;)", content_type,
      ignore.case = TRUE
    )) {
    return(NULL)
  }

  response <- read_http_payload(block)

  if (any(tolower(names(response$headers)) %in%
    c("transfer-encoding", "content-encoding"))) {
    return(NULL)
  }

  response$payload
}
