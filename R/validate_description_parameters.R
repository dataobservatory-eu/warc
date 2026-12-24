#' Validate Collection Description Parameters
#'
#' Validates the collection identifier, descriptive metadata, responsible
#' agents and resource membership before generating N-Triples statements.
#'
#' @inheritParams create_description
#' @return Invisibly TRUE if validation succeeds.
#' @keywords internal
#' @noRd

validate_description_parameters <- function(
  identifier,
  title = NULL,
  description = NULL,
  creator = NULL,
  publisher = NULL,
  year = NULL,
  manifest = NULL,
  curator = NULL,
  held_by = NULL
) {
  if (!is.character(identifier) ||
    length(identifier) != 1L ||
    is.na(identifier) ||
    !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", identifier) ||
    grepl("[[:space:]<>]", identifier)) {
    stop("The collection identifier must be an absolute IRI.",
      call. = FALSE
    )
  }

  fields <- list(title = title, description = description)

  for (field in names(fields)) {
    value <- fields[[field]]

    if (!is.null(value) &&
      (!is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(trimws(value)))) {
      stop("Invalid ", field, ".", call. = FALSE)
    }
  }

  if (!is.null(creator) && !inherits(creator, "person")) {
    stop("Creator must be a person object.", call. = FALSE)
  }

  agents <- list(
    publisher = publisher,
    curator = curator,
    held_by = held_by
  )

  for (field in names(agents)) {
    value <- agents[[field]]

    if (!is.null(value) && !inherits(value, "person")) {
      if (!is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(trimws(value))) {
        stop("Invalid ", field, ".", call. = FALSE)
      }
    }
  }

  if (!is.null(year) &&
    (!(is.character(year) || is.numeric(year)) ||
      length(year) != 1L ||
      is.na(year) ||
      !grepl("^[0-9]{4}$", as.character(year)))) {
    stop("Year must be a four-digit publication year.",
      call. = FALSE
    )
  }

  if (!is.null(manifest)) {
    validate_inventory_manifest(manifest)

    if (identifier %in% manifest$identifier) {
      stop("A collection cannot include itself.", call. = FALSE)
    }
  }

  invisible(TRUE)
}
