#' Read a WARC record content block
#'
#' Read the binary content block of a WARC record according
#' to its declared content length. Preserve the original
#' content bytes without interpreting their representation.
#'
#' The record terminator is consumed and checked, leaving
#' the connection positioned at the next WARC record.
#'
#' @param con An open binary connection positioned at the
#'   beginning of a WARC content block.
#' @param content_length The declared content block length
#'   in bytes, obtained from the WARC record header.
#'
#' @return A raw vector containing the original content block,
#'   excluding the record terminator.
#'
#' @details
#'   Incomplete content blocks and invalid record terminators
#'   produce an error. Reading a content block does not
#'   establish its fixity or interpret its payload.
#'
#' @keywords internal
#' @noRd

read_warc_block <- function(con, content_length) {
  if (!is.numeric(content_length) ||
    length(content_length) != 1L ||
    !is.finite(content_length) ||
    content_length < 0 ||
    content_length != floor(content_length)) {
    stop("Invalid WARC Content-Length.", call. = FALSE)
  }

  # Read the declared content block without interpreting its bytes.

  block <- readBin(
    con,
    what = "raw",
    n = content_length
  )

  if (length(block) != content_length) {
    stop("Truncated WARC content block.", call. = FALSE)
  }

  # Consume and check the record terminator.

  terminator <- readBin(con, what = "raw", n = 4L)

  if (!identical(terminator, as.raw(c(13, 10, 13, 10)))) {
    stop("Invalid WARC record terminator.", call. = FALSE)
  }

  block
}
