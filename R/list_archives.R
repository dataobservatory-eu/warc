#' List WARC constituents of a WACZ package
#'
#' Identify declared WARC constituents without materialising
#' the contents of a WACZ package.
#'
#' @param file Character scalar. Path to a local WACZ file.
#' @return A data frame with the following columns:
#'   \describe{
#'     \item{archive}{Character. Constituent path within
#'       the WACZ package.}
#'     \item{size}{Numeric. Constituent file size in bytes.}
#'     \item{size_label}{Character. Human-readable size
#'       expressed in IEC binary units.}
#'   }
#' @details Constituents are returned in manifest declaration
#'   order. Sizes are obtained from the ZIP inventory, not
#'   from the manifest declarations. For gzip-compressed
#'   WARC files, sizes refer to their compressed representation.
#' @seealso [observe_wacz()], [inspect_archive()],
#'   [extract_content()].
#' @export
#' @examples
#' list_archives(warc_example("delini-minimal.wacz"))
list_archives <- function(file) {
  observation <- observe_wacz(file)
  resources <- observation$datapackage$resources

  if (!is.data.frame(resources) ||
    !"path" %in% names(resources) ||
    !is.character(resources$path)) {
    stop("Missing or invalid WACZ resource declarations.",
      call. = FALSE
    )
  }

  archives <- resources$path[
    !is.na(resources$path) &
      grepl("\\.warc(\\.gz)?$", resources$path, ignore.case = TRUE)
  ]

  if (anyDuplicated(archives)) {
    stop("Duplicate WARC constituent declarations.", call. = FALSE)
  }

  position <- match(archives, observation$inventory$Name)

  if (anyNA(position)) {
    stop(
      "Declared WARC constituents missing from package: ",
      paste(archives[is.na(position)], collapse = ", "),
      call. = FALSE
    )
  }

  size <- as.numeric(observation$inventory$Length[position])

  data.frame(
    archive = archives,
    size = size,
    size_label = format_bytes(size),
    stringsAsFactors = FALSE
  )
}
