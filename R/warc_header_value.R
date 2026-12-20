#' Retrieve a declared header value
#'
#' @param headers A named character vector of header fields.
#' @param field A case-insensitive header field name.
#'
#' @return A character scalar, or NA if the field is absent
#'   or ambiguous.
#'
#' @keywords internal
#' @noRd

warc_header_value <- function(headers, field) {
  values <- headers[tolower(names(headers)) == tolower(field)]

  if (length(values) != 1L) {
    return(NA_character_)
  }

  unname(values)
}
