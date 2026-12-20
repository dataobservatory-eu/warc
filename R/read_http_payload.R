#' Read the payload of an archived HTTP response
#'
#' Separate the HTTP response header from the payload
#' contained in a WARC content block. Preserve both
#' components as original byte sequences.
#'
#' @param block A raw vector containing an archived HTTP
#'   response, obtained from a WARC content block.
#'
#' @return A named list containing:
#'   \describe{
#'     \item{status_line}{The HTTP response status line.}
#'     \item{headers}{A named character vector of HTTP
#'       header fields.}
#'     \item{header_bytes}{The original HTTP header bytes,
#'       including the terminating CRLF sequences.}
#'     \item{payload}{The remaining response bytes as a
#'       raw vector.}
#'   }
#'
#' @details
#'   Header fields retain their original names, order and
#'   multiplicity. Payload bytes are not decoded, decompressed
#'   or otherwise transformed. This function does not verify
#'   payload fixity or interpret HTTP transfer encodings.
#'
#' @keywords internal
#' @noRd

read_http_payload <- function(block) {
  if (!is.raw(block)) {
    stop("Expected a raw HTTP response block.", call. = FALSE)
  }

  # Locate the boundary between the HTTP header and payload.

  separator <- as.raw(c(13, 10, 13, 10))
  boundary <- grepRaw(separator, block, fixed = TRUE)

  if (!length(boundary)) {
    stop("Missing HTTP header terminator.", call. = FALSE)
  }

  header_end <- boundary + length(separator) - 1L
  header_bytes <- block[seq_len(header_end)]

  # Interpret a copy of the HTTP header.

  header_text <- rawToChar(
    block[seq_len(boundary - 1L)]
  )

  lines <- strsplit(
    header_text, "\r\n",
    fixed = TRUE
  )[[1]]

  status_line <- lines[1]

  if (!length(status_line) ||
    !grepl("^HTTP/[0-9.]+ [0-9]{3}( |$)", status_line)) {
    stop("Invalid HTTP response status line.", call. = FALSE)
  }

  headers <- lines[-1L]

  separator_position <- regexpr(":", headers, fixed = TRUE)

  if (any(separator_position <= 1L)) {
    stop("Malformed HTTP header field.", call. = FALSE)
  }

  fields <- substring(headers, 1L, separator_position - 1L)
  values <- trimws(substring(headers, separator_position + 1L))

  names(values) <- fields

  # Preserve the payload, including an empty response body.

  payload <- if (header_end < length(block)) {
    block[seq.int(header_end + 1L, length(block))]
  } else {
    raw()
  }

  list(
    status_line = status_line,
    headers = values,
    header_bytes = header_bytes,
    payload = payload
  )
}
