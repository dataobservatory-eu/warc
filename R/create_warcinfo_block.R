#' Construct a WARC archive information block
#'
#' Serialise archive information as application/warc-fields.
#'
#' @param fields A named character vector of archive
#'   information fields.
#'
#' @return A raw vector.
#' @keywords internal
#' @noRd

create_warcinfo_block <- function(fields) {
  if (!is.character(fields) ||
    !length(fields) ||
    is.null(names(fields)) ||
    anyNA(fields) ||
    anyNA(names(fields)) ||
    any(!nzchar(names(fields)))) {
    stop("Invalid archive information fields.",
      call. = FALSE
    )
  }

  if (any(grepl("[:[:space:]]", names(fields))) ||
    any(grepl("[\r\n]", fields))) {
    stop("Invalid archive information fields.",
      call. = FALSE
    )
  }

  charToRaw(enc2utf8(paste0(
    paste(
      paste0(names(fields), ": ", fields),
      collapse = "\r\n"
    ),
    "\r\n"
  )))
}
