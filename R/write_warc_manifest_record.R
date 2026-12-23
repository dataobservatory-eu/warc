#' Write a resource or metadata record
#'
#' Read a local source file as binary content, construct
#' the appropriate WARC record headers and serialise
#' the record to an open archive connection.
#'
#' @param con An open binary archive connection.
#' @param record A single row of a prepared and validated
#'   WARC manifest.
#' @param record_date The record creation time as POSIXct.
#' @param warcinfo_id The technical identifier of the
#'   associated warcinfo record, without angle brackets.
#'
#' @return Invisibly, the number of bytes written.
#' @keywords internal
#' @noRd

write_warc_manifest_record <- function(
  con,
  record,
  record_date,
  warcinfo_id
) {
  source <- file(record$file, open = "rb")
  on.exit(close(source), add = TRUE)

  size <- file.size(record$file)
  block <- readBin(source, what = "raw", n = size)

  if (length(block) != size) {
    stop("Incomplete source read: ", record$file,
      call. = FALSE
    )
  }

  if (record$record_type == "resource") {
    headers <- create_resource_headers(
      block = block,
      target_uri = record$target_uri,
      media_type = record$media_type,
      record_id = record$record_id,
      record_date = record_date
    )
  } else {
    headers <- create_metadata_headers(
      block = block,
      target_uri = record$target_uri,
      media_type = record$media_type,
      record_id = record$record_id,
      record_date = record_date,
      refers_to = if (is.na(record$refers_to)) {
        NULL
      } else {
        record$refers_to
      }
    )
  }

  headers <- c(
    headers,
    "WARC-Warcinfo-ID" = paste0("<", warcinfo_id, ">")
  )

  write_warc_record(con, headers, block)
}
