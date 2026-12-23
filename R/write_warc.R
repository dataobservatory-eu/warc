#' Write a WARC 1.1 archive
#'
#' Package local digital resources and associated metadata
#' into an uncompressed WARC 1.1 archive.
#'
#' @param file The destination archive path.
#' @param resources A data.frame with required columns
#'   `file`, `target_uri` and `media_type`. Optional columns
#'   are `record_type`, `record_id` and `refers_to`.
#' @param description Optional archive description.
#' @param record_date Record creation time as POSIXct.
#'   Defaults to the current time.
#' @param warcinfo_id Optional absolute URI identifying
#'   the archive information record.
#'
#' @return Invisibly, the absolute path of the written archive.
#'
#' @section Supported record types:
#' The writer supports three WARC 1.1 record types:
#' `warcinfo`, `resource` and `metadata`.
#'
#' Writing `request`, `response`, `revisit`, `conversion`
#' and `continuation` records is outside the current
#' writing profile. These restrictions do not apply to
#' archive observation.
#'
#' @details
#' Resources are read from local files without modification.
#' Missing technical record identifiers are generated
#' automatically. Documentary resource identifiers must
#' be supplied in the manifest.
#'
#' Existing destination files are not overwritten.
#' Remote acquisition is not performed by this function.
#'
#' @references
#' ISO 28500:2017, Information and documentation --
#' WARC file format.
#'
#' @seealso [observe_warc()], [verify_warc()]
#' @importFrom uuid UUIDgenerate
#' @importFrom utils packageVersion
#' @export

write_warc <- function(
  file,
  resources,
  description = NULL,
  record_date = Sys.time(),
  warcinfo_id = NULL
) {
  if (!is.character(file) ||
    length(file) != 1L ||
    is.na(file) ||
    !nzchar(file)) {
    stop("Invalid destination path.", call. = FALSE)
  }

  if (file.exists(file)) {
    stop("Destination already exists.", call. = FALSE)
  }

  if (!dir.exists(dirname(file))) {
    stop("Destination directory does not exist.",
      call. = FALSE
    )
  }

  manifest <- prepare_warc_manifest(resources)
  manifest$file <- validate_warc_sources(manifest)
  manifest <- assign_warc_record_ids(manifest)
  validate_warc_references(manifest)

  if (is.null(warcinfo_id)) {
    warcinfo_id <- paste0("urn:uuid:", UUIDgenerate())
  }

  if (warcinfo_id %in% manifest$record_id) {
    stop("Duplicate archive information record identifier.",
      call. = FALSE
    )
  }

  fields <- c(
    software = paste("warc", packageVersion("warc")),
    format = "WARC File Format 1.1"
  )

  if (!is.null(description)) {
    fields <- c(fields, description = description)
  }

  block <- create_warcinfo_block(fields)

  headers <- create_warcinfo_headers(
    block = block,
    record_id = warcinfo_id,
    record_date = record_date
  )

  con <- base::file(file, open = "wb")
  completed <- FALSE

  on.exit(
    {
      if (isOpen(con)) {
        close(con)
      }
      if (!completed) {
        unlink(file)
      }
    },
    add = TRUE
  )

  write_warc_record(con, headers, block)

  for (i in seq_len(nrow(manifest))) {
    write_warc_manifest_record(
      con = con,
      record = manifest[i, , drop = FALSE],
      record_date = record_date,
      warcinfo_id = warcinfo_id
    )
  }

  flush(con)
  completed <- TRUE

  invisible(normalizePath(
    file,
    winslash = "/", mustWork = TRUE
  ))
}
