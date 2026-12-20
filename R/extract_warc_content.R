#' Extract captured content from a WARC archive
#'
#' Materialise captured response payloads and directly archived
#' resources without modifying their archived byte sequences.
#'
#' Supports uncompressed and gzip-compressed WARC archives.
#' Each extracted resource receives a separate directory
#' corresponding to its original record position.
#'
#' @param file Path to a local WARC file.
#' @param destination A new or empty extraction directory.
#'   Defaults to a temporary directory.
#'
#' @return A data frame describing the extracted resources,
#'   including their original record identifiers, target URIs,
#'   capture dates, media types, paths and byte lengths.
#'
#' @details
#'   Revisit resolution, segmented records, transfer decoding
#'   and extraction provenance are not currently supported.
#'   Extraction does not establish payload fixity.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' resources <- extract_warc_content("data.warc.gz")
#' resources$path
#' }
extract_warc_content <- function(
  file,
  destination = tempfile("warc-content-", tmpdir = tempdir())
) {
  file <- normalizePath(file, winslash = "/", mustWork = TRUE)

  if (dir.exists(file) || file.size(file) == 0) {
    stop("Expected a non-empty WARC file.", call. = FALSE)
  }

  # Prevent extraction into an existing populated directory.

  if (dir.exists(destination)) {
    if (length(list.files(destination, all.files = TRUE, no.. = TRUE))) {
      stop("Extraction directory must be empty.", call. = FALSE)
    }
  } else {
    if (!dir.create(destination, recursive = TRUE)) {
      stop("Cannot create extraction directory.", call. = FALSE)
    }
  }

  destination <- normalizePath(
    destination,
    winslash = "/", mustWork = TRUE
  )

  # Detect the physical representation of the archive.

  signature <- readBin(file, what = "raw", n = 2L)
  compressed <- identical(signature, as.raw(c(31, 139)))

  con <- if (compressed) {
    gzfile(file, open = "rb")
  } else {
    base::file(file, open = "rb")
  }

  on.exit(close(con), add = TRUE)

  inventory <- list()
  position <- 0L

  repeat {
    header <- read_warc_header(con)

    if (is.null(header)) {
      break
    }

    position <- position + 1L

    block <- read_warc_block(con, header$content_length)

    record_type <- warc_header_value(header$headers, "WARC-Type")

    if (!record_type %in% c("response", "resource")) {
      next
    }

    record_id <- warc_header_value(header$headers, "WARC-Record-ID")
    target_uri <- warc_header_value(header$headers, "WARC-Target-URI")
    capture_date <- warc_header_value(header$headers, "WARC-Date")

    # Separate HTTP encapsulation from directly archived content.

    if (record_type == "response") {
      response <- read_http_payload(block)
      payload <- response$payload
      media_type <- warc_header_value(response$headers, "Content-Type")
      status_line <- response$status_line
    } else {
      payload <- block
      media_type <- warc_header_value(header$headers, "Content-Type")
      status_line <- NA_character_
    }

    # Reconstruct the contextual arrangement of captured resources.

    relative_path <- warc_content_path(
      target_uri = target_uri,
      media_type = media_type,
      status_line = status_line
    )

    path <- file.path(destination, relative_path)
    resource_dir <- dirname(path)

    if (!dir.exists(resource_dir)) {
      if (!dir.create(resource_dir, recursive = TRUE)) {
        stop("Cannot create resource directory.", call. = FALSE)
      }
    }

    # Prevent silent overwriting of previously extracted content.

    if (file.exists(path) || dir.exists(path)) {
      stop(
        paste("Extraction path collision:", relative_path),
        call. = FALSE
      )
    }

    writeBin(payload, path)

    inventory[[length(inventory) + 1L]] <- data.frame(
      position = position,
      record_id = record_id,
      record_type = record_type,
      target_uri = target_uri,
      capture_date = capture_date,
      media_type = media_type,
      status_line = status_line,
      relative_path = relative_path,
      path = path,
      bytes = length(payload),
      stringsAsFactors = FALSE
    )
  }

  if (!length(inventory)) {
    return(data.frame(
      position = integer(),
      record_id = character(),
      record_type = character(),
      target_uri = character(),
      capture_date = character(),
      media_type = character(),
      status_line = character(),
      relative_path = character(),
      path = character(),
      bytes = numeric()
    ))
  }

  do.call(rbind, inventory)
}
