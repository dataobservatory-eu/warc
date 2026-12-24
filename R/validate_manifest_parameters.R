#' Validate Manifest Parameters
#'
#' A validation utility for [create_warc_manifest()].
#' @keywords internal
#' @noRd

validate_manifest_parameters <- function(
  collection_root,
  prefix,
  namespace,
  uuid
) {
  if (!is.character(collection_root) ||
    length(collection_root) != 1L ||
    is.na(collection_root) ||
    !nzchar(collection_root) ||
    !dir.exists(collection_root)) {
    stop("collection_root must be an existing directory.",
      call. = FALSE
    )
  }

  if (!is.logical(uuid) ||
    length(uuid) != 1L ||
    is.na(uuid)) {
    stop("uuid must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.null(prefix)) {
    if (!is.character(prefix) ||
      length(prefix) != 1L ||
      is.na(prefix) ||
      !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", prefix) ||
      grepl("[[:space:]<>?#]", prefix) ||
      !endsWith(prefix, "/")) {
      stop("prefix must be an absolute URI ending in '/'.",
        call. = FALSE
      )
    }
  }

  if (!is.null(namespace)) {
    if (!is.character(namespace) ||
      length(namespace) != 1L ||
      is.na(namespace) ||
      !grepl("^[A-Za-z][A-Za-z0-9+.-]*:", namespace) ||
      grepl("[[:space:]<>]", namespace) ||
      !grepl("[/#:]$", namespace)) {
      stop("namespace must be an absolute URI namespace.",
        call. = FALSE
      )
    }
  }

  if (sum(!is.null(prefix), !is.null(namespace), uuid) > 1L) {
    stop("Use only one of prefix, namespace or uuid.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
