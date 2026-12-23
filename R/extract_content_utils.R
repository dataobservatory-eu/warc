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
  if (!is.character(file) || length(file) != 1L ||
    is.na(file) || !nzchar(file)) {
    stop("file must be a non-empty character scalar.",
      call. = FALSE
    )
  }

  if (!file.exists(file) || dir.exists(file)) {
    stop("Archive file does not exist: ", file, call. = FALSE)
  }

  size <- file.size(file)

  if (is.na(size)) {
    stop("Cannot determine archive file size: ", file,
      call. = FALSE
    )
  }

  if (size == 0) {
    stop("Archive file is empty: ", file, call. = FALSE)
  }

  if (!is.character(destination) || length(destination) != 1L ||
    is.na(destination) || !nzchar(destination)) {
    stop("destination must be a non-empty character scalar.",
      call. = FALSE
    )
  }

  if (file.exists(destination) && !dir.exists(destination)) {
    stop("destination must be a directory.", call. = FALSE)
  }

  categories <- c("files", "thumbnails", "views", "errors", "other")

  if (!is.null(content)) {
    if (!is.character(content) || !length(content) ||
      anyNA(content) || !all(content %in% categories)) {
      stop(
        "content must be NULL or a character vector containing: ",
        paste(categories, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }

  if (!is.null(archive)) {
    if (!is.character(archive) || length(archive) != 1L ||
      is.na(archive) || !nzchar(archive)) {
      stop(
        "archive must be NULL or a non-empty character scalar.",
        call. = FALSE
      )
    }
  }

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
