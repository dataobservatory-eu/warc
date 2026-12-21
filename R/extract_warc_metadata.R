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
#'
#' @seealso
#' [observe_warc()] for observing complete WARC record headers,
#' [extract_warc_content()] for recovering captured content, and
#' [verify_wacz()] for verifying package-level fixity.
#'
#' @name extract_warc_metadata
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#' destination <- extract_wacz(file)
#' warc_file <- file.path(destination, "archive", "data.warc.gz")
#'
#' # Representation information
#' head(extract_warc_representation(warc_file), 2)
#'
#' # Provenance information
#' head(extract_warc_provenance(warc_file), 2)
#'
#' # Context information
#' head(extract_warc_context(warc_file), 2)
#'
#' # Reference information
#' head(extract_warc_reference(warc_file), 2)
#'
#' # Fixity information
#' head(extract_warc_fixity(warc_file), 2)
#'
#' # Access rights information, where available
#' head(extract_warc_rights(warc_file), 2)
#'
#' unlink(destination, recursive = TRUE)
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
