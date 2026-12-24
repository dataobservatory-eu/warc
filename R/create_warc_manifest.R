#' Create a WARC Resource Manifest
#'
#' Create an editable manifest of resources arranged within
#' a curatorial directory for archival packaging.
#'
#' @param storage_root Character scalar identifying the root
#'   directory of the local storage environment.
#' @param rel_root Character scalar identifying the curatorial
#'   directory relative to \code{storage_root}. Defaults to
#'   the storage root itself.
#'
#' @return A data.frame suitable for \code{\link{write_warc}},
#'   including paths relative to the curatorial directory.
#'
#' @details
#' Resources are discovered recursively within the selected
#' curatorial directory. Their relative paths preserve the
#' filesystem arrangement independently of the storage location.
#'
#' Resource identifiers are initially allocated as UUID URNs
#' and may be replaced with existing identifiers during review.
#' Resource identifiers are distinct from WARC record identifiers.
#'
#' Media types are inferred from filename extensions and may
#' be reviewed or replaced before writing the archive.
#'
#' @examples
#' source_dir <- system.file(
#'   "extdata", "delini-minimal",
#'   package = "warc",
#'   mustWork = TRUE
#' )
#'
#' storage_root <- tempfile("warc-")
#' dir.create(storage_root)
#'
#' file.copy(source_dir, storage_root, recursive = TRUE)
#'
#' manifest <- create_warc_manifest(
#'   storage_root = storage_root,
#'   rel_root = "delini-minimal"
#' )
#'
#' manifest
#'
#' unlink(storage_root, recursive = TRUE)
#'
#' @importFrom uuid UUIDgenerate
#' @export

create_warc_manifest <- function(
  storage_root,
  rel_root = "."
) {
  if (!is.character(storage_root) ||
    length(storage_root) != 1L ||
    is.na(storage_root) ||
    !dir.exists(storage_root)) {
    stop("storage_root must be an existing directory.",
      call. = FALSE
    )
  }

  if (!is.character(rel_root) ||
    length(rel_root) != 1L ||
    is.na(rel_root) ||
    !nzchar(rel_root) ||
    grepl(
      "^[/\\\\]|^[A-Za-z]:|(^|[/\\\\])\\.\\.($|[/\\\\])",
      rel_root
    )) {
    stop("rel_root must be a relative directory path.",
      call. = FALSE
    )
  }

  storage_root <- normalizePath(
    storage_root,
    winslash = "/",
    mustWork = TRUE
  )

  root <- file.path(storage_root, rel_root)

  if (!dir.exists(root)) {
    stop("The curatorial directory does not exist.",
      call. = FALSE
    )
  }

  root <- normalizePath(
    root,
    winslash = "/",
    mustWork = TRUE
  )

  rel_path <- list.files(
    path = root,
    recursive = TRUE,
    full.names = FALSE,
    all.files = TRUE,
    include.dirs = FALSE,
    no.. = TRUE
  )

  if (!length(rel_path)) {
    stop("The curatorial directory contains no files.",
      call. = FALSE
    )
  }

  manifest <- data.frame(
    rel_path = rel_path,
    file = file.path(root, rel_path),
    target_uri = paste0(
      "urn:uuid:",
      UUIDgenerate(n = length(rel_path))
    ),
    media_type = guess_media_type(rel_path),
    stringsAsFactors = FALSE
  )

  prepare_warc_manifest(manifest)
}
