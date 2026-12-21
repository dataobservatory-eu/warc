#' Read the capture index of a WACZ package
#'
#' Read declared capture index entries directly from the CDXJ
#' index of a WACZ package without materialising its constituents.
#'
#' @param file Path to a local WACZ file.
#'
#' @return A data frame containing URL keys, capture timestamps
#'   and declared capture metadata.
#'
#' @details
#'   Index entries retain their original order and multiplicity.
#'   Timestamps are preserved as character strings.
#'   Reading the index does not establish the validity of its
#'   digest declarations, record offsets or capture completeness.
#'
#' @seealso [read_wacz_pages()], [observe_wacz()],
#'   [observe_warc()], [verify_warc()].
#' @importFrom jsonlite fromJSON
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#' index <- read_wacz_index(file)
#'
#' names(index)
#' head(index)
read_wacz_index <- function(file) {
  observation <- observe_wacz(file)
  member <- "indexes/index.cdx"

  if (!member %in% observation$inventory$Name) {
    stop("Missing WACZ capture index.", call. = FALSE)
  }

  con <- unz(observation$file, member, open = "rb")
  on.exit(close(con), add = TRUE)

  lines <- readLines(con, encoding = "UTF-8", warn = FALSE)

  if (!length(lines)) {
    return(data.frame(
      urlkey = character(),
      timestamp = character()
    ))
  }

  # Separate the CDXJ prefix from the JSON object.

  matches <- regmatches(
    lines,
    regexec("^([^ ]+) +([^ ]+) +(.+)$", lines)
  )

  if (any(lengths(matches) != 4L)) {
    stop("Malformed CDXJ index entry.", call. = FALSE)
  }

  urlkey <- vapply(matches, `[`, character(1), 2L)
  timestamp <- vapply(matches, `[`, character(1), 3L)
  json <- vapply(matches, `[`, character(1), 4L)

  entries <- fromJSON(
    paste0("[", paste(json, collapse = ","), "]")
  )

  if (!is.data.frame(entries) ||
    nrow(entries) != length(lines)) {
    stop("Invalid CDXJ capture metadata.", call. = FALSE)
  }

  if (any(c("urlkey", "timestamp") %in% names(entries))) {
    stop("Conflicting CDXJ field names.", call. = FALSE)
  }

  data.frame(
    urlkey = urlkey,
    timestamp = timestamp,
    entries,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}
