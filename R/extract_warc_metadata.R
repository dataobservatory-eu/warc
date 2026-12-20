#' Extract archival metadata from a WARC file
#'
#' Project observed WARC header fields into OAIS-oriented
#' information categories. These preliminary projections
#' preserve declared metadata without semantic inference.
#'
#' @param file Path to a local WARC file.
#'
#' @return A named list of header vectors, identified by
#'   their original WARC record identifiers where available.
#'   Empty vectors indicate unavailable information.
#' @name extract_warc_metadata
#'
#' @examples
#' \dontrun{
#' extract_warc_fixity("data.warc.gz")
#' extract_warc_reference("data.warc.gz")
#' }
NULL

#' @rdname extract_warc_metadata
#' @export
extract_warc_representation <- function(file) {
  select_warc_headers(file, c(
    "Content-Type",
    "WARC-Identified-Payload-Type"
  ))
}

#' @rdname extract_warc_metadata
#' @export
extract_warc_provenance <- function(file) {
  select_warc_headers(file, c(
    "WARC-Date",
    "WARC-Type",
    "WARC-Warcinfo-ID",
    "WARC-Refers-To",
    "WARC-Profile"
  ))
}

#' @rdname extract_warc_metadata
#' @export
extract_warc_context <- function(file) {
  select_warc_headers(file, c(
    "WARC-Target-URI",
    "WARC-Concurrent-To",
    "WARC-Refers-To",
    "WARC-Refers-To-Target-URI",
    "WARC-Refers-To-Date",
    "WARC-Segment-Origin-ID"
  ))
}

#' @rdname extract_warc_metadata
#' @export
extract_warc_reference <- function(file) {
  select_warc_headers(file, c(
    "WARC-Record-ID",
    "WARC-Target-URI"
  ))
}

#' @rdname extract_warc_metadata
#' @export
extract_warc_fixity <- function(file) {
  select_warc_headers(file, c(
    "WARC-Block-Digest",
    "WARC-Payload-Digest"
  ))
}

#' @rdname extract_warc_metadata
#' @export
extract_warc_rights <- function(file) {
  select_warc_headers(file, "WARC-Rights")
}

# Select declared header fields without changing their values,
# original order, spelling or multiplicity.
select_warc_headers <- function(file, fields) {
  records <- observe_warc(file)$records

  result <- lapply(records, function(record) {
    headers <- record$headers

    headers[
      tolower(names(headers)) %in% tolower(fields)
    ]
  })

  # Preserve existing record identifiers.
  # Missing identifiers remain missing.
  names(result) <- vapply(records, function(record) {
    headers <- record$headers

    ids <- headers[
      tolower(names(headers)) == "warc-record-id"
    ]

    if (length(ids) == 1L) {
      unname(ids)
    } else {
      NA_character_
    }
  }, character(1))

  result
}
