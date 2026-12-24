#' Validate an Inventory Manifest
#'
#' @param manifest A reviewed collection manifest.
#' @return Invisibly TRUE if validation succeeds.
#' @keywords internal
#' @noRd

validate_inventory_manifest <- function(manifest) {
  required <- c("identifier", "rel_path", "media_type")

  if (!is.data.frame(manifest) ||
    !nrow(manifest) ||
    anyDuplicated(names(manifest)) ||
    !all(required %in% names(manifest))) {
    stop("A non-empty inventory manifest is required.",
      call. = FALSE
    )
  }

  for (field in required) {
    values <- manifest[[field]]

    if (!is.character(values) ||
      anyNA(values) ||
      any(!nzchar(trimws(values)))) {
      stop("Invalid or missing values in ", field, ".",
        call. = FALSE
      )
    }
  }

  if (any(!grepl(
    "^[A-Za-z][A-Za-z0-9+.-]*:",
    manifest$identifier
  )) ||
    any(grepl("[[:space:]<>]", manifest$identifier))) {
    stop("Resource identifiers must be absolute IRIs.",
      call. = FALSE
    )
  }

  if (anyDuplicated(manifest$identifier)) {
    stop("Resource identifiers must be unique within the inventory.",
      call. = FALSE
    )
  }

  if (anyDuplicated(manifest$rel_path)) {
    stop("Relative paths must be unique within the inventory.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
