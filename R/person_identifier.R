#' Extract a Bibliographic Agent Identifier
#'
#' @param x A single person object.
#' @return An identifier IRI or NA_character_.
#' @keywords internal
#' @noRd

person_identifier <- function(x) {
  if (!inherits(x, "person") || length(x) != 1L) {
    stop("A single person object is required.", call. = FALSE)
  }

  comments <- x$comment

  prefixes <- c(
    ORCID = "https://orcid.org/",
    ROR = "https://ror.org/"
  )

  for (scheme in names(prefixes)) {
    value <- comments[names(comments) %in% scheme]

    if (length(value) > 1L) {
      stop("Multiple ", scheme, " identifiers.", call. = FALSE)
    }

    if (length(value) == 1L) {
      value <- unname(value)

      if (is.na(value) || !nzchar(trimws(value))) {
        stop("Invalid ", scheme, " identifier.", call. = FALSE)
      }

      prefix <- unname(prefixes[scheme])

      if (startsWith(value, prefix)) {
        return(value)
      }

      return(paste0(prefix, value))
    }
  }

  NA_character_
}
