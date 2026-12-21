#' Observe a Web ARChive (WARC)
#'
#' Observe the sequence of records and their declared header fields
#' in a WARC file. Supports uncompressed and gzip-compressed files.
#'
#' Content blocks are traversed without interpreting or retaining
#' their payloads. Observation does not establish record integrity.
#'
#' @param file Path to a local WARC file.
#'
#' @return A named list containing file observations and a list
#'   of WARC record headers.
#'
#' @seealso
#' [observe_wacz()], [extract_wacz()],
#' [extract_warc_content()], [extract_warc_metadata()].
#'
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#' destination <- extract_wacz(file)
#'
#' warc_file <- file.path(destination, "archive", "data.warc.gz")
#' observation <- observe_warc(warc_file)
#'
#' length(observation$records)
#' observation$records[[1]]
#'
#' unlink(destination, recursive = TRUE)
observe_warc <- function(file) {
  file <- normalizePath(file, winslash = "/", mustWork = TRUE)

  if (dir.exists(file) || file.size(file) == 0) {
    stop("Expected a non-empty WARC file.", call. = FALSE)
  }

  # Detect gzip compression from the file signature rather than
  # relying on the filename extension.
  signature <- readBin(file, what = "raw", n = 2L)
  compressed <- identical(signature, as.raw(c(31, 139)))

  con <- if (compressed) {
    gzfile(file, open = "rb")
  } else {
    base::file(file, open = "rb")
  }

  on.exit(close(con), add = TRUE)

  records <- list()

  repeat {
    # Each record begins with a WARC version declaration.
    version <- readLines(con, n = 1L, warn = FALSE)

    if (!length(version)) {
      break
    }

    if (!version %in% c("WARC/1.0", "WARC/1.1")) {
      stop("Unexpected WARC version declaration.", call. = FALSE)
    }

    # Read header fields until the empty line separating
    # the header from the binary content block.
    headers <- character()

    repeat {
      line <- readLines(con, n = 1L, warn = FALSE)

      if (!length(line)) {
        stop("Incomplete WARC header.", call. = FALSE)
      }

      if (!nzchar(line)) {
        break
      }

      headers <- c(headers, line)
    }

    # Preserve repeated fields and their original order.
    # Split each header only at its first colon.
    separator <- regexpr(":", headers, fixed = TRUE)

    if (any(separator <= 1L)) {
      stop("Malformed WARC header field.", call. = FALSE)
    }

    fields <- substring(headers, 1L, separator - 1L)
    values <- trimws(substring(headers, separator + 1L))

    names(values) <- fields

    # Content-Length determines the binary record boundary.
    content_length <- values[
      tolower(fields) == "content-length"
    ]

    if (length(content_length) != 1L ||
      !grepl("^[0-9]+$", content_length)) {
      stop("Invalid WARC Content-Length.", call. = FALSE)
    }

    remaining <- as.numeric(content_length)

    if (!is.finite(remaining)) {
      stop("Unsupported WARC Content-Length.", call. = FALSE)
    }

    # Traverse the content block in bounded chunks to avoid
    # loading potentially large binary payloads into memory.
    while (remaining > 0) {
      chunk <- readBin(
        con,
        what = "raw",
        n = min(remaining, 65536L)
      )

      if (!length(chunk)) {
        stop("Truncated WARC content block.", call. = FALSE)
      }

      remaining <- remaining - length(chunk)
    }

    # Each WARC record ends with two CRLF sequences.
    terminator <- readBin(con, what = "raw", n = 4L)

    if (!identical(terminator, as.raw(c(13, 10, 13, 10)))) {
      stop("Invalid WARC record terminator.", call. = FALSE)
    }

    records[[length(records) + 1L]] <- list(
      version = version,
      headers = values
    )
  }

  list(
    file = file,
    bytes = file.size(file),
    compressed = compressed,
    records = records
  )
}
