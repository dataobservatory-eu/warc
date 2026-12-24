#' Load Package Data
#'
#' @param name Character scalar naming a package dataset.
#'
#' @return The requested dataset.
#' @importFrom utils data
#' @keywords internal
#' @noRd

load_package_data <- function(name) {
  env <- new.env(parent = emptyenv())
  data(list = name, package = "warc", envir = env)
  get(name, envir = env, inherits = FALSE)
}
