#' Extract captured content from a web archive
#'
#' Recover selected categories of captured content from a WARC
#' or WACZ archive.
#'
#' @param file Character scalar. Path to a local WARC or WACZ
#'   archive.
#' @param destination Character scalar. Root directory of the
#'   recovered collection. Defaults to a temporary directory.
#' @param content Character vector. Content categories to extract:
#'   `"files"`, `"thumbnails"`, `"views"`, `"errors"` or `"other"`.
#'   Defaults to `NULL`, selecting all supported categories.
#' @param archive Character scalar. Path of a WARC constituent
#'   within a WACZ package. Defaults to `NULL`, selecting the
#'   first available WARC constituent.
#'
#' @return A tibble describing recovered resources and their
#'   archival and filesystem context.
#'   Relative paths are expressed relative to `destination`.
#'
#' @details
#'   The filesystem vocabulary follows the conventions used
#'   by fscontext and gitless.
#'
#'   This preliminary implementation validates arguments and
#'   returns an empty inventory without extracting content.
#'
#' @export
#'
#' @examples
#' extract_content(warc_example("delini-minimal.wacz"))
extract_content <- function(
    file,
    destination = tempfile("warc-content-"),
    content = NULL,
    archive = NULL
) {
  if (!is.character(file) || length(file) != 1L ||
      is.na(file) || !nzchar(file)) {
    stop("file must be a non-empty character scalar.", call. = FALSE)
  }

  if (!file.exists(file) || dir.exists(file)) {
    stop("Archive file does not exist: ", file, call. = FALSE)
  }

  if (file.size(file) == 0) {
    stop("Archive file is empty: ", file, call. = FALSE)
  }

  if (!is.character(destination) || length(destination) != 1L ||
      is.na(destination) || !nzchar(destination)) {
    stop(
      "destination must be a non-empty character scalar.",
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

  initialise_extract_content_return()

}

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
