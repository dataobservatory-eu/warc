#' Read the page inventory of a WACZ package
#'
#' Read declared page observations directly from the JSON Lines
#' page inventory of a WACZ package without materialising its
#' constituents.
#'
#' @param file Path to a local WACZ file.
#'
#' @return A named list containing inventory metadata and a
#'   data frame of declared page observations.
#'
#' @details
#'   Page observations are preserved in their original order.
#'   Repeated observations are not removed. The inventory does
#'   not establish the completeness of the archived content.
#'
#' @seealso [observe_wacz()], [observe_warc()], [verify_wacz()].
#' @importFrom jsonlite fromJSON
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#' inventory <- read_wacz_pages(file)
#'
#' inventory$metadata
#' inventory$pages
read_wacz_pages <- function(file) {
  observation <- observe_wacz(file)
  member <- "pages/pages.jsonl"

  if (!member %in% observation$inventory$Name) {
    stop("Missing WACZ page inventory.", call. = FALSE)
  }

  con <- unz(observation$file, member, open = "rb")
  on.exit(close(con), add = TRUE)

  lines <- readLines(con, encoding = "UTF-8", warn = FALSE)

  if (!length(lines)) {
    stop("WACZ page inventory is empty.", call. = FALSE)
  }

  metadata <- fromJSON(lines[1L])

  pages <- if (length(lines) > 1L) {
    fromJSON(paste0("[", paste(lines[-1L], collapse = ","), "]"))
  } else {
    data.frame()
  }

  list(
    metadata = metadata,
    pages = pages
  )
}
