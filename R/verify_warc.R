#' Verify the fixity of WARC records
#'
#' Compare declared block and payload digests with independently
#' calculated digests of archived byte sequences.
#'
#' Supports uncompressed and gzip-compressed WARC archives
#' and hexadecimal SHA-1 and SHA-256 digest declarations.
#'
#' @param file Path to a local WARC file.
#'
#' @return A data frame containing record identifiers, record
#'   types, declared and observed digests, and verification
#'   results. Missing or unsupported verification evidence
#'   is represented by NA.
#'
#' @details
#'   Block verification is independent of payload verification.
#'   Payload verification currently supports directly archived
#'   resources and supported HTTP responses.
#'
#'   Verification does not establish archival authenticity
#'   or full WARC conformance.
#'
#' @seealso [verify_wacz()], [observe_warc()],
#'   [extract_warc_fixity()], [extract_warc_content()].
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#' destination <- extract_wacz(file)
#' warc_file <- file.path(destination, "archive", "data.warc.gz")
#'
#' verification <- verify_warc(warc_file)
#' verification[, c("record_type", "block_valid", "payload_valid")]
#'
#' unlink(destination, recursive = TRUE)
verify_warc <- function(file) {
  file <- normalizePath(file, winslash = "/", mustWork = TRUE)

  if (dir.exists(file) || is.na(file.size(file)) ||
    file.size(file) <= 0) {
    stop("Expected a non-empty WARC file.", call. = FALSE)
  }

  compressed <- identical(
    readBin(file, what = "raw", n = 2L),
    as.raw(c(31, 139))
  )

  con <- if (compressed) {
    gzfile(file, open = "rb")
  } else {
    base::file(file, open = "rb")
  }

  on.exit(close(con), add = TRUE)

  inventory <- list()

  repeat {
    header <- read_warc_header(con)

    if (is.null(header)) {
      break
    }

    headers <- header$headers
    block <- read_warc_block(con, header$content_length)

    block_digest <- warc_header_value(
      headers, "WARC-Block-Digest"
    )

    payload_digest <- warc_header_value(
      headers, "WARC-Payload-Digest"
    )

    block_result <- verify_warc_digest(block, block_digest)

    payload <- if (!is.na(payload_digest)) {
      warc_payload_bytes(headers, block)
    } else {
      NULL
    }

    payload_result <- verify_warc_digest(payload, payload_digest)

    position <- length(inventory) + 1L

    inventory[[position]] <- data.frame(
      position = position,
      record_id = warc_header_value(headers, "WARC-Record-ID"),
      record_type = warc_header_value(headers, "WARC-Type"),
      block_digest = block_digest,
      block_observed = block_result$observed,
      block_valid = block_result$valid,
      payload_digest = payload_digest,
      payload_observed = payload_result$observed,
      payload_valid = payload_result$valid,
      stringsAsFactors = FALSE
    )
  }

  do.call(rbind, inventory)
}
