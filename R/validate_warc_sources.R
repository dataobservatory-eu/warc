#' Validate WARC manifest source files
#'
#' Establish that all source files declared in a prepared
#' WARC manifest exist and are readable. Resolve their
#' absolute filesystem paths without modifying the files.
#'
#' @param manifest A prepared WARC resource manifest.
#'
#' @return A character vector of absolute source file paths,
#'   in manifest order.
#' @keywords internal
#' @noRd

validate_warc_sources <- function(manifest) {
  files <- manifest$file

  missing <- !file.exists(files)

  if (any(missing)) {
    stop(
      "Source files do not exist: ",
      paste(unique(files[missing]), collapse = ", "),
      call. = FALSE
    )
  }

  directories <- dir.exists(files)

  if (any(directories)) {
    stop(
      "Source paths must not be directories: ",
      paste(unique(files[directories]), collapse = ", "),
      call. = FALSE
    )
  }

  unreadable <- file.access(files, mode = 4L) != 0L

  if (any(unreadable)) {
    stop(
      "Source files are not readable: ",
      paste(unique(files[unreadable]), collapse = ", "),
      call. = FALSE
    )
  }

  normalizePath(files, winslash = "/", mustWork = TRUE)
}
