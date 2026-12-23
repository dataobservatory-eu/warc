#' Construct common WARC record headers
#'
#' Construct the common headers of a WARC 1.1 record,
#' including its technical identifier, creation time
#' and block digest.
#'
#' @param block A raw content block.
#' @param record_type The WARC record type.
#' @param record_id An absolute record URI without
#'   angle brackets.
#' @param record_date The record creation time as POSIXct.
#'
#' @return A named character vector.
#' @importFrom digest digest
#' @keywords internal
#' @noRd

create_record_headers <- function(
  block,
  record_type,
  record_id,
  record_date
) {
  if (!is.raw(block)) {
    stop("block must be a raw vector.", call. = FALSE)
  }

  if (!is.character(record_type) ||
    length(record_type) != 1L ||
    is.na(record_type) ||
    !record_type %in% c("warcinfo", "resource", "metadata")) {
    stop("Unsupported record type.", call. = FALSE)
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
    "WARC-Type" = record_type,
    "WARC-Record-ID" = paste0("<", record_id, ">"),
    "WARC-Date" = format(
      record_date,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    "WARC-Block-Digest" = paste0(
      "sha256:",
      digest(block, algo = "sha256", serialize = FALSE)
    )
  )
}
