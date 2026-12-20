#' Derive a safe filename for captured content
#'
#' @param target_uri The declared target URI.
#' @param media_type The declared content media type.
#'
#' @return A filesystem-safe filename.
#'
#' @keywords internal
#' @noRd

warc_content_filename <- function(target_uri, media_type) {
  filename <- ""

  if (!is.na(target_uri)) {
    path <- sub("[?#].*$", "", target_uri)
    path <- sub("^[A-Za-z][A-Za-z0-9+.-]*://[^/]*", "", path)

    if (!endsWith(path, "/")) {
      filename <- basename(path)
    }
  }

  # Restrict filenames to portable filesystem characters.

  filename <- gsub("[^A-Za-z0-9._-]", "_", filename)
  filename <- sub("^[.]+", "", filename)
  filename <- sub("[.]+$", "", filename)

  if (!nzchar(filename)) {
    filename <- "index"
  }

  if (grepl(
    "^(CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9])(\\.|$)",
    filename,
    ignore.case = TRUE
  )) {
    filename <- paste0("_", filename)
  }

  filename <- substr(filename, 1L, 180L)

  # Supply an extension when the URI does not provide one.

  if (!grepl("\\.[A-Za-z0-9]+$", filename)) {
    extensions <- c(
      "text/html" = ".html",
      "text/css" = ".css",
      "text/plain" = ".txt",
      "text/javascript" = ".js",
      "application/javascript" = ".js",
      "application/json" = ".json",
      "application/pdf" = ".pdf",
      "image/jpeg" = ".jpg",
      "image/png" = ".png",
      "image/webp" = ".webp",
      "image/svg+xml" = ".svg"
    )

    media_type <- tolower(trimws(sub(";.*$", "", media_type)))
    extension <- unname(extensions[media_type])

    if (is.na(extension)) {
      extension <- ".bin"
    }

    filename <- paste0(filename, extension)
  }

  filename
}
