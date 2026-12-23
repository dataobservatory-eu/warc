#' Construct WARC archive information record headers
#'
#' Construct the headers of a WARC 1.1 warcinfo record
#' and calculate its block digest.
#'
#' @param block A raw archive information block.
#' @param record_id The technical record identifier as
#'   an absolute URI without angle brackets.
#' @param record_date The record creation time as POSIXct.
#'
#' @return A named character vector of WARC header fields.
#' @importFrom digest digest
#' @keywords internal
#' @noRd

create_warcinfo_headers <- function(
    block,
    record_id,
    record_date) {
  if (!is.raw(block)) {
    stop("block must be a raw vector.", call. = FALSE)
  }

  if (!is.character(record_id) ||
      length(record_id) != 1L ||
      is.na(record_id) ||
      !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", record_id) ||
      grepl("[[:space:]<>]", record_id)) {
    stop("Expected an absolute record URI.", call. = FALSE)
  }

  if (!inherits(record_date, "POSIXct") ||
      length(record_date) != 1L ||
      !is.finite(as.numeric(record_date))) {
    stop("Invalid record creation time.", call. = FALSE)
  }

  c(
    "WARC-Type" = "warcinfo",
    "WARC-Record-ID" = paste0("<", record_id, ">"),
    "WARC-Date" = format(
      record_date,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    "Content-Type" = "application/warc-fields",
    "WARC-Block-Digest" = paste0(
      "sha256:",
      digest(block, algo = "sha256", serialize = FALSE)
    )
  )
}
