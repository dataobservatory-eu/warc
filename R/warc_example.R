#' Example web archives
#'
#' Locate example web archives distributed with the package.
#'
#' @param file Character. Name of an example archive.
#'   If `NULL`, list the available examples.
#'
#' @return A character vector of filenames or an absolute
#'   path to the requested example archive.
#' @export
#' @examples
#' warc_example()
#' warc_example("delini-minimal.wacz")
warc_example <- function(file = NULL) {
  if (is.null(file)) {
    return(list.files(system.file("extdata", package = "warc")))
  }

  system.file(
    "extdata", file,
    package = "warc",
    mustWork = TRUE
  )
}
