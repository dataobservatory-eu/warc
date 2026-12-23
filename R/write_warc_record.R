#' Write a WARC 1.1 record
#'
#' Serialise a WARC record to an open binary connection.
#' Calculate the content length from the supplied raw
#' content block.
#'
#' @param con An open binary connection.
#' @param headers A named character vector of WARC
#'   header fields, excluding Content-Length.
#' @param block A raw vector containing the record block.
#'
#' @return Invisibly, the number of bytes written.
#' @keywords internal
#' @noRd

write_warc_record <- function(con, headers, block) {
  if (!is.raw(block)) {
    stop("block must be a raw vector.", call. = FALSE)
  }

  if (!is.character(headers) ||
    is.null(names(headers)) ||
    anyNA(headers) ||
    anyNA(names(headers)) ||
    any(!nzchar(names(headers)))) {
    stop("Invalid WARC headers.", call. = FALSE)
  }

  if (any(grepl("[:[:space:]]", names(headers))) ||
    any(grepl("[\r\n]", headers))) {
    stop("Invalid WARC header fields.", call. = FALSE)
  }

  if ("content-length" %in% tolower(names(headers))) {
    stop("Content-Length is calculated automatically.",
      call. = FALSE
    )
  }

  headers <- c(
    headers,
    "Content-Length" = sprintf("%.0f", length(block))
  )

  header_bytes <- charToRaw(enc2utf8(paste0(
    paste(
      c("WARC/1.1", paste0(names(headers), ": ", headers)),
      collapse = "\r\n"
    ),
    "\r\n\r\n"
  )))

  separator <- as.raw(c(13, 10, 13, 10))

  writeBin(header_bytes, con)
  writeBin(block, con)
  writeBin(separator, con)

  invisible(length(header_bytes) +
    length(block) + length(separator))
}
