#' Inspect web archives
#'
#' Inspect the format, declared archival date, file size
#' and basic structural validity of local web archives.
#'
#' @param file Character vector. Paths to local files.
#' @return A data frame with one row per supplied file
#'   and the following columns:
#'   \describe{
#'     \item{filename}{Character. Filename without its
#'       directory path.}
#'     \item{format}{Character. Recognised archive format:
#'       `"warc"`, `"warc.gz"` or `"wacz"`.
#'       `NA` if the format cannot be recognised.}
#'     \item{valid}{Logical. Whether the archive passed
#'       basic structural inspection.}
#'     \item{size}{Numeric. File size in bytes.}
#'     \item{size_label}{Character. Human-readable file size
#'       expressed in IEC binary units (B, KiB, MiB, GiB
#'       or TiB), rounded to two decimal places.}
#'     \item{archive_date}{POSIXct. Declared archival date
#'       in UTC, or `NA` if unavailable.}
#'   }
#' @details
#'   The archival date is obtained from the `created` field
#'   of the WACZ data package manifest or the `WARC-Date`
#'   header of the initial WARC record if it is a warcinfo
#'   record. Filesystem timestamps are not substituted for
#'   missing archival dates.
#'
#'   Basic structural inspection does not establish fixity,
#'   authenticity, content recoverability or full conformance
#'   with the relevant archive specifications.
#'
#'   Input order and duplicate entries are preserved.
#'   Unrecognised, missing and unreadable files are retained
#'   in the inventory with `valid = FALSE`.
#'
#' @seealso [observe_warc()], [observe_wacz()],
#'   [verify_warc()], [verify_wacz()], [extract_content()].
#' @export
#' @examples
#' inspect_archive(warc_example("delini-minimal.wacz"))
inspect_archive <- function(file) {
  if (!is.character(file)) {
    stop("file must be a character vector.", call. = FALSE)
  }

  results <- lapply(file, inspect_archive_single)
  size <- file.size(file)

  data.frame(
    filename = basename(file),
    format = vapply(results, function(x) x$format, character(1)),
    valid = vapply(results, function(x) x$valid, logical(1)),
    size = size,
    size_label = format_bytes(size),
    archive_date = as.POSIXct(
      vapply(results, function(x) x$archive_date, character(1)),
      format = "%Y-%m-%dT%H:%M:%OSZ",
      tz = "UTC"
    ),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}


#' Inspect a single web archive
#'
#' @inheritParams inspect_archive
#' @return A list of format, archive_date and valid.
#' @importFrom utils head
#' @keywords internal
#' @noRd

inspect_archive_single <- function(file) {
  result <- list(
    format = NA_character_,
    archive_date = NA_character_,
    valid = FALSE
  )

  if (is.na(file) || !nzchar(file) ||
    !file.exists(file) || dir.exists(file)) {
    return(result)
  }

  tryCatch(
    {
      signature <- readBin(file, what = "raw", n = 10L)

      if (identical(head(signature, 4L), as.raw(c(80, 75, 3, 4)))) {
        observation <- observe_wacz(file)
        result$format <- "wacz"

        created <- observation$datapackage$created

        if (is.character(created) && length(created) == 1L) {
          result$archive_date <- created
        }

        result$valid <- TRUE
        return(result)
      }

      compressed <- identical(
        head(signature, 2L), as.raw(c(31, 139))
      )

      con <- if (compressed) {
        gzfile(file, open = "rb")
      } else {
        base::file(file, open = "rb")
      }

      on.exit(close(con), add = TRUE)

      header <- readBin(con, what = "raw", n = 10L)

      if (!identical(header, charToRaw("WARC/1.0\r\n")) &&
        !identical(header, charToRaw("WARC/1.1\r\n"))) {
        return(result)
      }

      result$format <- if (compressed) "warc.gz" else "warc"

      close(con)

      con <- if (compressed) {
        gzfile(file, open = "rb")
      } else {
        base::file(file, open = "rb")
      }

      record <- read_warc_header(con)

      if (identical(
        warc_header_value(record$headers, "WARC-Type"),
        "warcinfo"
      )) {
        result$archive_date <- warc_header_value(
          record$headers, "WARC-Date"
        )
      }

      result$valid <- TRUE
      result
    },
    error = function(e) {
      result
    },
    warning = function(w) {
      result
    }
  )
}
