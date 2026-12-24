#' Extract captured content from a WARC archive
#'
#' Materialise captured response payloads and directly archived
#' resources without modifying their archived byte sequences.
#'
#' Supports uncompressed and gzip-compressed WARC archives.
#' Extracted resources are arranged according to their target URIs
#' and resource categories.
#'
#' @param file Path to a local WARC file.
#' @param destination A new or empty extraction directory.
#'   Defaults to a temporary directory.
#'
#' @return A data frame describing the extracted resources,
#'   including their original record identifiers, target URIs,
#'   capture dates, media types, paths and byte lengths.
#'   Multiple records may refer to the same materialised file.
#'
#' @details
#'   Repeated captures with identical target URIs and payload
#'   bytes are materialised only once.
#'   Each source record retains a separate inventory entry.
#'   Conflicting extraction paths are resolved by appending
#'   the source record position to the filename.
#'
#'   Revisit resolution, segmented records, transfer decoding
#'   and extraction provenance are not currently supported.
#'   Extraction does not establish payload fixity.
#'
#' @seealso
#' [extract_wacz()] for materialising WACZ package constituents,
#' [observe_warc()] for observing WARC record headers, and
#' [extract_warc_metadata()] for extracting archival information.
#'
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#' destination <- extract_wacz(file)
#' warc_file <- file.path(destination, "archive", "data.warc.gz")
#'
#' # Recover captured content.
#' content_dir <- tempfile("warc-content-")
#' resources <- extract_warc_content(
#'   warc_file,
#'   destination = content_dir
#' )
#'
#' # Examine the recovered resources.
#' resources[, c("relative_path", "media_type", "bytes")]
#'
#' # Examine the recovered photographic representations.
#' resources[resources$media_type == "image/jpeg", ]
#'
#' # Examine captured HTTP errors.
#' resources[grepl("^errors/", resources$relative_path), ]
#'
#' # Remove temporary extraction directories.
#' unlink(c(destination, content_dir), recursive = TRUE)
#' Extract captured content from a WARC archive
#'
#' Materialise captured response payloads and directly archived
#' resources without modifying their archived byte sequences.
#'
#' Supports uncompressed and gzip-compressed WARC archives.
#' Extracted resources are arranged according to their target URIs
#' and resource categories.
#'
#' @param file Path to a local WARC file.
#' @param destination A new or empty extraction directory.
#'   Defaults to a temporary directory.
#'
#' @return A data frame describing the extracted resources,
#'   including their original record identifiers, target URIs,
#'   capture dates, media types, paths and byte lengths.
#'   Multiple records may refer to the same materialised file.
#'
#' @details
#'   Repeated captures with identical target URIs and payload
#'   bytes are materialised only once.
#'   Each source record retains a separate inventory entry.
#'   Conflicting extraction paths are resolved by appending
#'   the source record position to the filename.
#'
#'   A progress bar is displayed for archives containing
#'   more than 100 WARC records.
#'
#'   Revisit resolution, segmented records, transfer decoding
#'   and extraction provenance are not currently supported.
#'   Extraction does not establish payload fixity.
#'
#' @seealso
#' [extract_wacz()] for materialising WACZ package constituents,
#' [observe_warc()] for observing WARC record headers, and
#' [extract_warc_metadata()] for extracting archival information.
#'
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#' destination <- extract_wacz(file)
#' warc_file <- file.path(destination, "archive", "data.warc.gz")
#'
#' # Recover captured content.
#' content_dir <- tempfile("warc-content-")
#' resources <- extract_warc_content(
#'   warc_file,
#'   destination = content_dir
#' )
#'
#' # Examine the recovered resources.
#' resources[, c("relative_path", "media_type", "bytes")]
#'
#' # Examine the recovered photographic representations.
#' resources[resources$media_type == "image/jpeg", ]
#'
#' # Examine captured HTTP errors.
#' resources[grepl("^errors/", resources$relative_path), ]
#'
#' # Remove temporary extraction directories.
#' unlink(c(destination, content_dir), recursive = TRUE)
#' @importFrom utils txtProgressBar setTxtProgressBar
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
    destination, winslash = "/", mustWork = TRUE
  )

  # Display progress for larger archives.
  total <- length(observe_warc(file)$records)
  pb <- NULL

  if (total > 100L) {
    message("Processing ", total, " WARC records...")
    pb <- utils::txtProgressBar(max = total, style = 3)
    on.exit(close(pb), add = TRUE)
  }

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

    if (!is.null(pb)) {
      utils::setTxtProgressBar(pb, position)
    }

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

    # Arrange captured resources without overwriting content.
    relative_path <- warc_content_path(
      target_uri = target_uri,
      media_type = media_type,
      status_line = status_line
    )

    relative_path <- resolve_warc_content_path(
      destination = destination,
      relative_path = relative_path,
      target_uri = target_uri,
      payload = payload,
      position = position,
      inventory = inventory
    )

    path <- file.path(destination, relative_path)
    resource_dir <- dirname(path)

    if (!dir.exists(resource_dir)) {
      if (!dir.create(resource_dir, recursive = TRUE)) {
        stop("Cannot create resource directory.", call. = FALSE)
      }
    }

    # Materialise content unless already recovered.
    if (!file.exists(path)) {
      writeBin(payload, path)
    }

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
