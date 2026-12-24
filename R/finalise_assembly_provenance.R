#' Finalise Information Package Assembly Provenance
#'
#' Adds an observed end timestamp to the existing packaging activity
#' without regenerating its provenance statements.
#'
#' @param file Path to the existing provenance.nt file.
#' @param ended_at Activity end time as a POSIXct value.
#' @return Invisibly, the updated provenance statements.
#' @importFrom ntriples iri n_triple
#' @keywords internal
#' @noRd

finalise_assembly_provenance <- function(
  file,
  ended_at = Sys.time()
) {
  statements <- readLines(file, encoding = "UTF-8")
  prov <- "http://www.w3.org/ns/prov#"

  # Identify the existing packaging activity.
  activity <- grep(
    "^<[^>]+> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/prov#Activity> \\.$",
    statements,
    value = TRUE
  )

  if (length(activity) != 1L) {
    stop("Expected one packaging activity.", call. = FALSE)
  }

  identifier <- sub("^<([^>]+)>.*$", "\\1", activity)

  # Locate the original activity start time.
  start_prefix <- paste0(
    "<", identifier, "> <", prov, "startedAtTime> "
  )

  started <- statements[startsWith(statements, start_prefix)]

  if (length(started) != 1L) {
    stop("Expected one activity start time.", call. = FALSE)
  }

  timestamp <- sub('^[^"]*"([^"]+)".*$', "\\1", started)

  started_at <- as.POSIXct(
    sub("\\+00:00$", "", timestamp),
    format = "%Y-%m-%dT%H:%M:%OS",
    tz = "UTC"
  )

  validate_provenance_parameters(
    identifier = identifier,
    started_at = started_at,
    ended_at = ended_at
  )

  # Prevent silent modification of a completed activity.
  end_prefix <- paste0(
    "<", identifier, "> <", prov, "endedAtTime> "
  )

  if (any(startsWith(statements, end_prefix))) {
    stop("Packaging activity is already finalised.", call. = FALSE)
  }

  attr(ended_at, "tzone") <- "UTC"

  statements <- c(
    statements,
    n_triple(
      iri(identifier),
      iri(paste0(prov, "endedAtTime")),
      ended_at
    )
  )

  writeLines(enc2utf8(statements), file, useBytes = TRUE)

  invisible(statements)
}
