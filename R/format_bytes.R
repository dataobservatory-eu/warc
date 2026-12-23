#' Format byte sizes using IEC binary units
#'
#' Convert numeric byte sizes into human-readable character
#' strings using powers of 1024.
#'
#' @param bytes Numeric vector. Non-negative sizes in bytes.
#' @return Character vector with sizes expressed in B, KiB,
#'   MiB, GiB or TiB, rounded to two decimal places.
#'   Missing values are preserved.
#' @keywords internal
#' @noRd

format_bytes <- function(bytes) {
  if (!is.numeric(bytes)) {
    stop("bytes must be numeric.", call. = FALSE)
  }

  if (any(bytes < 0 | is.infinite(bytes), na.rm = TRUE)) {
    stop("bytes must be finite and non-negative.", call. = FALSE)
  }

  units <- c("B", "KiB", "MiB", "GiB", "TiB")
  result <- rep(NA_character_, length(bytes))
  valid <- !is.na(bytes)

  values <- bytes[valid]

  exponent <- pmin(
    floor(log(pmax(values, 1), base = 1024)),
    length(units) - 1L
  )

  result[valid] <- sprintf(
    "%.2f %s",
    values / 1024^exponent,
    units[exponent + 1L]
  )

  result
}
