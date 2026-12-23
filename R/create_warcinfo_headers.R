#' Construct WARC archive information record headers
#'
#' @param block A raw archive information block.
#' @param record_id An absolute record URI without
#'   angle brackets.
#' @param record_date The record creation time as POSIXct.
#'
#' @return A named character vector of WARC header fields.
#' @keywords internal
#' @noRd

create_warcinfo_headers <- function(
  block,
  record_id,
  record_date
) {
  c(
    create_record_headers(
      block = block,
      record_type = "warcinfo",
      record_id = record_id,
      record_date = record_date
    ),
    "Content-Type" = "application/warc-fields"
  )
}
