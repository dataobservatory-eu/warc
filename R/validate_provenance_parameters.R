#' Validate Information Package Provenance Parameters
#'
#' Validates the activity identifier, curatorial agents and temporal
#' boundaries before generating provenance statements.
#'
#' @inheritParams create_provenance
#' @return Invisibly TRUE if validation succeeds.
#' @keywords internal
#' @noRd

validate_provenance_parameters <- function(
  identifier,
  curator = NULL,
  started_at,
  ended_at = NULL
) {
  if (!is.character(identifier) ||
    length(identifier) != 1L ||
    is.na(identifier) ||
    !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", identifier) ||
    grepl("[[:space:]<>]", identifier)) {
    stop("The activity identifier must be an absolute IRI.",
      call. = FALSE
    )
  }

  if (!is.null(curator) && !inherits(curator, "person")) {
    if (!is.character(curator) ||
      length(curator) != 1L ||
      is.na(curator) ||
      !nzchar(trimws(curator))) {
      stop("Invalid curator.", call. = FALSE)
    }
  }

  if (!inherits(started_at, "POSIXct") ||
    length(started_at) != 1L ||
    !is.finite(as.numeric(started_at))) {
    stop("Invalid activity start time.", call. = FALSE)
  }

  if (!is.null(ended_at)) {
    if (!inherits(ended_at, "POSIXct") ||
      length(ended_at) != 1L ||
      !is.finite(as.numeric(ended_at))) {
      stop("Invalid activity end time.", call. = FALSE)
    }

    if (as.numeric(ended_at) < as.numeric(started_at)) {
      stop("The activity cannot end before it starts.",
        call. = FALSE
      )
    }
  }

  invisible(TRUE)
}
