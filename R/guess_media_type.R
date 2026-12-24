#' Guess Media Types from Filename Extensions
#'
#' Infers media types using the curated filename extension
#' dictionary provided by the package.
#'
#' @param file A character vector of filenames or file paths.
#'
#' @return A character vector of media types, in the same order
#'   and of the same length as \code{file}.
#'
#' @details
#' Extension matching is case-insensitive. Unknown or missing
#' extensions return \code{application/octet-stream}.
#' Missing input values return \code{NA_character_}.
#'
#' Files do not need to exist. The function does not inspect
#' file contents or verify their encoding formats.
#'
#' @seealso \code{\link{media_type_lookup}}
#'
#' @examples
#' guess_media_type(c("survey.csv", "photo.JPG", "metadata.ttl"))
#' guess_media_type(c("README", "unknown.xyz123"))
#'
#' @importFrom tools file_ext
#' @export
guess_media_type <- function(file) {
  if (!is.character(file)) {
    stop("file must be a character vector.", call. = FALSE)
  }

  extension <- tolower(file_ext(file))

  lookup <- load_package_data("media_type_lookup")

  media_type <- lookup$media_type[
    match(extension, lookup$extension)
  ]

  media_type[is.na(media_type)] <- "application/octet-stream"
  media_type[is.na(file)] <- NA_character_

  media_type
}
