#' Report web archive inspection results
#'
#' Display basic archive properties in the console.
#'
#' @param inspection A one-row data frame returned by
#'   [inspect_archive()].
#' @return Invisibly, NULL. Called for its side effects.
#' @keywords internal
#' @noRd

report_archive_inspection <- function(inspection) {
  archive_date <- if (is.na(inspection$archive_date)) {
    "Not declared"
  } else {
    format(
      inspection$archive_date,
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    ) |>
      paste("UTC")
  }

  message(
    "Web archive inspection\n",
    "  Archive: ", inspection$filename, "\n",
    "  Format: ", toupper(inspection$format), "\n",
    "  Size: ", inspection$size_label, "\n",
    "  Archival date: ", archive_date, "\n",
    "  Basic inspection: ",
    if (inspection$valid) "passed" else "failed"
  )

  invisible(NULL)
}
