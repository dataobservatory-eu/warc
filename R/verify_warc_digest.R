#' Verify a declared WARC digest
#'
#' Compare a declared digest with independently calculated
#' fixity information from a raw byte sequence.
#'
#' @param bytes A raw vector.
#' @param declared Character. The declared WARC digest.
#'
#' @return A named list containing the observed digest and
#'   a logical verification result. Unsupported or unavailable
#'   declarations return NA.
#'
#' @importFrom digest digest
#' @keywords internal
#' @noRd

verify_warc_digest <- function(bytes, declared) {
  result <- list(
    observed = NA_character_,
    valid = NA
  )

  if (is.na(declared) || !is.raw(bytes)) {
    return(result)
  }

  parts <- strsplit(declared, ":", fixed = TRUE)[[1]]

  if (length(parts) != 2L) {
    return(result)
  }

  algorithm <- gsub("-", "", tolower(parts[1L]))
  expected <- tolower(parts[2L])

  lengths <- c(sha1 = 40L, sha256 = 64L)

  if (!algorithm %in% names(lengths)) {
    return(result)
  }

  if (nchar(expected) != lengths[[algorithm]] ||
    !grepl("^[0-9a-f]+$", expected)) {
    return(result)
  }

  observed <- digest(
    bytes,
    algo = algorithm,
    serialize = FALSE
  )

  list(
    observed = paste0(algorithm, ":", observed),
    valid = identical(observed, expected)
  )
}
