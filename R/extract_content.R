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
  validate_extract_content_parameters(
    file, destination, content, archive
  )

  inspection <- inspect_archive(file)

  if (!inspection$valid) {
    stop("Invalid web archive.", call. = FALSE)
  }

  report_archive_inspection(inspection)

  if (inspection$format == "wacz") {
    unpacked <- extract_wacz(file)
    on.exit(unlink(unpacked, recursive = TRUE), add = TRUE)

    archives <- list.files(
      unpacked,
      pattern = "\\.warc(\\.gz)?$",
      recursive = TRUE
    )

    if (is.null(archive)) {
      archive <- archives[1L]
    }

    if (!length(archive) || !archive %in% archives) {
      stop("WARC constituent not found.", call. = FALSE)
    }

    source <- file.path(unpacked, archive)
  } else {
    source <- file
    archive <- basename(file)
  }

  resources <- extract_warc_content(source, destination)

  category <- sub("/.*$", "", resources$relative_path)
  category[category == "content"] <- "files"

  inventory <- data.frame(
    archive = rep(archive, nrow(resources)),
    position = resources$position,
    record_id = resources$record_id,
    record_type = resources$record_type,
    target_uri = resources$target_uri,
    capture_date = resources$capture_date,
    media_type = resources$media_type,
    status_line = resources$status_line,
    category = category,
    rel_path = resources$relative_path,
    full_path = resources$path,
    filename = basename(resources$path),
    dir_path = dirname(resources$path),
    extension = tools::file_ext(resources$path),
    size = resources$bytes
  )

  if (!is.null(content)) {
    inventory <- inventory[inventory$category %in% content, ]
  }

  inventory
}
