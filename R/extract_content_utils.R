#' Validate content extraction parameters
#'
#' @inheritParams extract_content
#' @return Invisibly, NULL. Raises an error if any parameter
#'   is invalid.
#' @keywords internal
#' @noRd

validate_extract_content_parameters <- function(
    file,
    destination,
    content,
    archive
) {
  # Existing validation code goes here.

  invisible(NULL)
}

#' Initialise return value
#' @keywords internal
#' @noRd
initialise_extract_content_return <- function() {
  data.frame(
    archive = character(),
    position = integer(),
    record_id = character(),
    record_type = character(),
    target_uri = character(),
    capture_date = character(),
    media_type = character(),
    status_line = character(),
    category = character(),
    rel_path = character(),
    full_path = character(),
    filename = character(),
    dir_path = character(),
    extension = character(),
    size = double()
  )
}
