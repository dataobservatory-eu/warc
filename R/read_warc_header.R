#' Read a WARC record header
#'
#' Read and interpret a WARC record header from a binary
#' connection while preserving its original byte sequence.
#' The connection remains positioned at the beginning of
#' the record content block.
#'
#' Supports WARC versions 1.0 and 1.1. Header fields retain
#' their original names, order and multiplicity.
#'
#' @param con An open binary connection positioned at the
#'   beginning of a WARC record.
#'
#' @return A named list containing:
#'   \describe{
#'     \item{version}{The declared WARC version.}
#'     \item{headers}{A named character vector of header fields.}
#'     \item{header_bytes}{The original header as a raw vector,
#'       including the terminating CRLF sequences.}
#'     \item{content_length}{The declared content block length
#'       in bytes.}
#'   }
#'   Returns \code{NULL} at the end of the archive.
#'
#' @details
#'   Incomplete or malformed headers produce an error.
#'   Header interpretation does not establish record integrity
#'   or full WARC conformance. Folded header fields are not
#'   currently supported.
#'
#' @importFrom utils head tail
#' @keywords internal
#' @noRd

read_warc_header <- function(con) {
  separator <- as.raw(c(13, 10, 13, 10))
  header_bytes <- raw()

  repeat {
    byte <- readBin(con, what = "raw", n = 1L)

    if (!length(byte)) {
      if (!length(header_bytes)) {
        return(NULL)
      }

      stop("Incomplete WARC header.", call. = FALSE)
    }

    header_bytes <- c(header_bytes, byte)

    if (length(header_bytes) >= 4L &&
      identical(tail(header_bytes, 4L), separator)) {
      break
    }
  }

  # Interpret a copy of the header without modifying its bytes.

  header_text <- rawToChar(
    head(header_bytes, -4L)
  )

  lines <- strsplit(
    header_text, "\r\n",
    fixed = TRUE
  )[[1]]

  version <- lines[1]

  if (!version %in% c("WARC/1.0", "WARC/1.1")) {
    stop("Unexpected WARC version declaration.", call. = FALSE)
  }

  headers <- lines[-1L]

  separator_position <- regexpr(":", headers, fixed = TRUE)

  if (any(separator_position <= 1L)) {
    stop("Malformed WARC header field.", call. = FALSE)
  }

  fields <- substring(headers, 1L, separator_position - 1L)
  values <- trimws(substring(headers, separator_position + 1L))

  names(values) <- fields

  content_length <- values[
    tolower(fields) == "content-length"
  ]

  if (length(content_length) != 1L ||
    !grepl("^[0-9]+$", content_length)) {
    stop("Invalid WARC Content-Length.", call. = FALSE)
  }

  content_length <- as.numeric(content_length)

  if (!is.finite(content_length)) {
    stop("Unsupported WARC Content-Length.", call. = FALSE)
  }

  list(
    version = version,
    headers = values,
    header_bytes = header_bytes,
    content_length = content_length
  )
}
