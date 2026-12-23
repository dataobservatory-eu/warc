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
    file = file,
    destination = destination,
    content = content,
    archive = archive
  )

  inspection <- inspect_archive(file)

  if (!inspection$valid) {
    stop(
      "Not a recognised, structurally readable web archive: ",
      file,
      call. = FALSE
    )
  }

  report_archive_inspection(inspection)

  format <- inspection$format

  switch(format,
    "warc" = ,
    "warc.gz" = message(
      "WARC archive: ", basename(file)
    ),
    "wacz" = message(
      "WACZ archive: ", basename(file)
    ),
    stop(
      "Unsupported web archive format: ", format,
      call. = FALSE
    )
  )

  initialise_extract_content_return()
}
