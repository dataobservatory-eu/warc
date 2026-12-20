#' Derive a relative extraction path for captured content
#'
#' Preserve the hierarchy of captured web resources using
#' their target URIs. Arrange supplementary visual
#' representations and unsuccessful HTTP responses separately.
#'
#' @param target_uri The declared target URI.
#' @param media_type The declared content media type.
#' @param status_line The HTTP response status line, or
#'   NA for directly archived resources.
#'
#' @return A relative filesystem path.
#'
#' @details
#'   ArchiveWeb.page thumbnail and view URI conventions
#'   are recognised explicitly. Query strings and fragments
#'   are excluded from filesystem paths.
#'
#'   This function does not resolve path collisions or
#'   create filesystem directories.
#'
#' @keywords internal
#' @noRd

warc_content_path <- function(
  target_uri,
  media_type,
  status_line = NA_character_
) {
  category <- "content"
  uri <- target_uri

  if (is.na(uri) || !nzchar(uri)) {
    return(file.path(
      "other",
      warc_content_filename(uri, media_type)
    ))
  }

  # Recognise supplementary visual representations.

  if (startsWith(uri, "urn:thumbnail:")) {
    category <- "thumbnails"
    uri <- sub("^urn:thumbnail:", "", uri)
  } else if (startsWith(uri, "urn:view:")) {
    category <- "views"
    uri <- sub("^urn:view:", "", uri)
  }

  # Arrange unsuccessful HTTP responses separately.

  if (!is.na(status_line) &&
    !grepl("^HTTP/[0-9.]+ 2[0-9]{2}( |$)", status_line)) {
    category <- "errors"
  }

  # Retain the original web resource hierarchy.

  if (!grepl("^https?://", uri, ignore.case = TRUE)) {
    return(file.path(
      "other",
      warc_content_filename(uri, media_type)
    ))
  }

  uri <- sub("[?#].*$", "", uri)
  uri <- sub("^https?://", "", uri, ignore.case = TRUE)

  components <- strsplit(uri, "/", fixed = TRUE)[[1]]

  if (any(components %in% c(".", ".."))) {
    stop("Unsafe target URI path.", call. = FALSE)
  }

  components <- components[nzchar(components)]

  if (!length(components)) {
    stop("Missing target URI authority.", call. = FALSE)
  }

  # Separate the directory hierarchy from the filename.

  if (length(components) > 1L && !endsWith(uri, "/")) {
    directories <- components[-length(components)]
  } else {
    directories <- components
  }

  directories <- vapply(
    directories,
    function(x) {
      x <- gsub("[^A-Za-z0-9._-]", "_", x)
      x <- sub("^[.]+", "", x)
      x <- sub("[.]+$", "", x)

      if (!nzchar(x)) {
        x <- "_"
      }

      if (grepl(
        "^(CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9])(\\.|$)",
        x,
        ignore.case = TRUE
      )) {
        x <- paste0("_", x)
      }

      substr(x, 1L, 180L)
    },
    character(1),
    USE.NAMES = FALSE
  )

  filename <- warc_content_filename(target_uri, media_type)

  # Use the underlying page URI for supplementary images.

  if (category %in% c("thumbnails", "views")) {
    filename <- warc_content_filename(
      paste0("https://", uri),
      media_type
    )

    filename <- paste0(
      sub("\\.[^.]+$", "", filename),
      ".png"
    )
  }

  do.call(
    file.path,
    as.list(c(category, directories, filename))
  )
}
