#' Observe a Web Archive Collection (WACZ)
#'
#' Observe the structure and declared metadata of a WACZ package
#' without persistently materialising its constituents.
#'
#' Observations do not establish the validity, integrity or
#' authenticity of the archival package.
#'
#' @param file Path to a local WACZ file.
#'
#' @return A named list of package observations and declarations.
#'
#' @seealso
#' [verify_wacz()] for verifying declared resource fixity,
#' [extract_wacz()] for materialising package constituents,
#' [observe_warc()] for observing embedded WARC records, and
#' [warc_example()] for locating example archives.
#'
#' @importFrom utils unzip
#' @importFrom jsonlite fromJSON
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#'
#' observation <- observe_wacz(file)
#' observation$inventory
#' observation$datapackage
#'
#' # Verify the declared fixity information.
#' verification <- verify_wacz(file)
#' verification$valid
observe_wacz <- function(file) {
  # Observe the source package independently of its declarations.
  file <- normalizePath(file, winslash = "/", mustWork = TRUE)

  if (dir.exists(file)) {
    stop("The source must be a WACZ file.", call. = FALSE)
  }

  bytes <- file.size(file)

  if (is.na(bytes) || bytes <= 0) {
    stop("WACZ file is empty or unreadable.", call. = FALSE)
  }

  # Observe the ZIP inventory without extracting its constituents.
  inventory <- unzip(file, list = TRUE)

  if (anyDuplicated(inventory$Name)) {
    stop("Duplicate archive member paths.", call. = FALSE)
  }

  # Read JSON metadata directly through a ZIP connection.
  # Preserve declarations without independently verifying them.
  read_metadata <- function(member) {
    con <- unz(file, member, open = "rb")
    on.exit(close(con), add = TRUE)

    lines <- readLines(con, encoding = "UTF-8", warn = FALSE)

    fromJSON(paste(lines, collapse = "\n"))
  }

  if (!"datapackage.json" %in% inventory$Name) {
    stop("Missing WACZ data package manifest.", call. = FALSE)
  }

  datapackage <- read_metadata("datapackage.json")

  # Observe integrity declarations when available.
  datapackage_digest <- NULL

  if ("datapackage-digest.json" %in% inventory$Name) {
    datapackage_digest <- read_metadata("datapackage-digest.json")
  }

  list(
    file = file,
    bytes = bytes,
    inventory = inventory,
    datapackage = datapackage,
    datapackage_digest = datapackage_digest
  )
}
