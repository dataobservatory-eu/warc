#' Resolve an extraction path without overwriting content
#'
#' Reuse identical previously extracted resources or assign
#' a distinct filename using the source record position.
#'
#' @param destination Extraction directory.
#' @param relative_path Proposed relative extraction path.
#' @param target_uri Original target URI.
#' @param payload Raw payload bytes.
#' @param position WARC record position.
#' @param inventory Previously extracted resource entries.
#'
#' @return A relative extraction path.
#' @importFrom tools file_ext file_path_sans_ext
#' @keywords internal
#' @noRd

resolve_warc_content_path <- function(
    destination, relative_path, target_uri,
    payload, position, inventory
) {
  # Reuse an identical previously extracted resource.
  for (entry in inventory) {
    if (!is.na(target_uri) &&
        identical(entry$target_uri, target_uri) &&
        file.exists(entry$path) &&
        !dir.exists(entry$path) &&
        file.size(entry$path) == length(payload)) {
      existing <- readBin(
        entry$path, "raw", n = length(payload)
      )

      if (identical(existing, payload)) {
        return(entry$relative_path)
      }
    }
  }

  if (!file.exists(file.path(destination, relative_path))) {
    return(relative_path)
  }

  # Resolve collisions using the source record position.
  extension <- tools::file_ext(relative_path)
  stem <- tools::file_path_sans_ext(relative_path)

  suffix <- if (nzchar(extension)) {
    paste0(".", extension)
  } else {
    ""
  }

  candidate <- paste0(stem, "--record-", position, suffix)
  counter <- 1L

  while (file.exists(file.path(destination, candidate))) {
    candidate <- paste0(
      stem, "--record-", position, "-", counter, suffix
    )
    counter <- counter + 1L
  }

  candidate
}
