#' Extract a Web Archive Collection (WACZ)
#'
#' Materialise the constituents of a WACZ package in a filesystem
#' directory, optionally documenting the extraction activity using
#' RiC-O and PROV-O.
#'
#' Extraction preserves the original relative paths and does not
#' interpret WARC records or verify declared package checksums.
#'
#' @param file Path to a local WACZ file.
#' @param destination A new or empty extraction directory.
#'   Defaults to a temporary directory.
#' @param provenance Logical. Generate extraction provenance?
#' @param record_set_id Optional existing Record Set IRI.
#' @param record_set_label,record_set_description Optional
#'   documentary description.
#' @param storage_id,environment_id,curator_id Optional contextual IRIs.
#'
#' @return Invisibly, the absolute path to the extraction directory.
#'
#' @seealso
#' [observe_wacz()] for observing package structure,
#' [verify_wacz()] for verifying declared fixity information,
#' [observe_warc()] for observing embedded WARC records, and
#' [extract_warc_content()] for recovering captured content.
#'
#' @importFrom utils unzip
#' @importFrom uuid UUIDgenerate
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#'
#' # Extract the package constituents.
#' destination <- extract_wacz(file)
#' list.files(destination, recursive = TRUE)
#'
#' # Extract with documentary provenance.
#' provenance_dir <- extract_wacz(
#'   file,
#'   provenance = TRUE,
#'   record_set_label = "Dēliņi Minimal Collection"
#' )
#'
#' readLines(file.path(provenance_dir, ".warc", "provenance.nt"))
#'
#' # Remove temporary extraction directories.
#' unlink(c(destination, provenance_dir), recursive = TRUE)
extract_wacz <- function(
  file,
  destination = tempfile("wacz-", tmpdir = tempdir()),
  provenance = FALSE,
  record_set_id = NULL,
  record_set_label = NULL,
  record_set_description = NULL,
  storage_id = NULL,
  environment_id = NULL,
  curator_id = NULL
) {
  # Locate the source without modifying it.
  file <- normalizePath(file, winslash = "/", mustWork = TRUE)

  if (dir.exists(file)) {
    stop("The source must be a WACZ file.", call. = FALSE)
  }

  # Inspect the package inventory before materialising anything.
  inventory <- unzip(file, list = TRUE)
  members <- inventory$Name

  if (!"datapackage.json" %in% members) {
    stop("Missing WACZ data package manifest.", call. = FALSE)
  }

  # Reject unsafe or ambiguous archive member paths.
  unsafe <- grepl(
    "^/|^[A-Za-z]:|\\\\|(^|/)\\.\\.?(/|$)|:",
    members
  )

  if (any(unsafe) || anyDuplicated(members)) {
    stop("Unsafe or duplicate archive member paths.", call. = FALSE)
  }

  # Reserve the provenance namespace when generating provenance.
  if (provenance &&
    any(grepl("^\\.warc(/|$)", members, ignore.case = TRUE))) {
    stop("Archive conflicts with provenance directory.", call. = FALSE)
  }

  # Prevent extraction into an existing populated directory.
  if (dir.exists(destination)) {
    existing <- list.files(
      destination,
      all.files = TRUE, no.. = TRUE
    )

    if (length(existing)) {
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

  # Record the temporal boundaries of materialisation.
  started_at <- Sys.time()

  unzip(
    zipfile = file,
    exdir = destination,
    overwrite = FALSE
  )

  completed_at <- Sys.time()

  # Confirm that the expected constituents were materialised.
  # Directory entries are not documentary files.
  file_members <- members[!endsWith(members, "/")]
  extracted_files <- file.path(destination, file_members)

  if (!all(file.exists(extracted_files)) ||
    any(dir.exists(extracted_files))) {
    stop("Extraction is incomplete.", call. = FALSE)
  }

  # Generate an identifier only for the new extraction activity.
  if (provenance) {
    activity_id <- paste0("urn:uuid:", UUIDgenerate())

    write_extraction_provenance(
      source = file,
      destination = destination,
      extracted_files = extracted_files,
      activity_id = activity_id,
      started_at = started_at,
      completed_at = completed_at,
      record_set_id = record_set_id,
      record_set_label = record_set_label,
      record_set_description = record_set_description,
      storage_id = storage_id,
      environment_id = environment_id,
      curator_id = curator_id
    )
  }

  invisible(destination)
}
