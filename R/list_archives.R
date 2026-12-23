#' List constituent web archives
#'
#' List the individual WARC archives available in a web
#' archive file without materialising their contents.
#'
#' A Web ARChive (WARC) file contains a sequence of archival
#' records. A Web Archive Collection Zipped (WACZ) package
#' can contain one or more WARC files, together with indexes,
#' page inventories and descriptive metadata.
#'
#' @param file Character scalar. Path to a local WARC,
#'   gzip-compressed WARC or WACZ file.
#' @return A data frame with the following columns:
#'   \describe{
#'     \item{archive}{Character. Constituent path within
#'       a WACZ package, or the filename of a standalone
#'       WARC archive.}
#'     \item{size}{Numeric. Archive file size in bytes.}
#'     \item{size_label}{Character. Human-readable size
#'       expressed in IEC binary units.}
#'   }
#' @details
#' For WACZ packages, constituents are returned in manifest
#' declaration order. Sizes are obtained from the ZIP
#' inventory rather than the manifest declarations.
#'
#' A standalone WARC file is not a package of archives.
#' For convenience, it is returned as a single-row data
#' frame, accompanied by an informational message.
#'
#' For gzip-compressed WARC files, sizes refer to their
#' compressed representation.
#'
#' The function performs basic archive inspection but does
#' not verify the integrity of the archival records.
#'
#' @seealso [observe_wacz()], [inspect_archive()],
#'   [extract_content()].
#' @export
#' @examples
#' list_archives(warc_example("delini-minimal.wacz"))
list_archives <- function(file) {

  if (!is.character(file) || length(file) != 1L ||
      is.na(file) || !nzchar(file)) {
    stop("file must be a non-empty character scalar.",
         call. = FALSE
    )
  }

  inspection <- inspect_archive(file)

  if (!inspection$valid ||
      !identical(inspection$format, "wacz")) {
    stop("list_archives() requires a valid WACZ package.",
         call. = FALSE
    )
  }

  if (inspection$format %in% c("warc", "warc.gz")) {
    message(
      "Standalone WARC archive: no subordinate archives to list."
    )

    return(data.frame(
      archive = inspection$filename,
      size = inspection$size,
      size_label = inspection$size_label,
      stringsAsFactors = FALSE
    ))
  }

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
