#' Curated Media Type Lookup Table
#'
#' A reference dictionary for inferring media types from filename
#' extensions, based on the dictionaries distributed with the
#' mime R package and Debian, enriched with IANA registration
#' information and manually curated preferences.
#'
#' @format A data frame with six variables:
#' \describe{
#'   \item{extension}{Normalised lowercase filename extension.}
#'   \item{media_type}{Preferred media type for the extension.}
#'   \item{candidates}{Number of distinct source-supported media types.}
#'   \item{iana_registered}{Whether the preferred media type occurs
#'     in the downloaded IANA registry snapshot.}
#'   \item{source}{Sources supporting the preferred mapping, or
#'     "curation" for a manually introduced fallback.}
#'   \item{rationale}{Explanation of the curation decision, where
#'     applicable.}
#' }
#'
#' @details
#' The dictionary supports extension-based inference rather than
#' authoritative file format identification. Where source mappings
#' disagree, documented curation decisions establish a preferred
#' media type or a generic binary fallback.
#'
#' @source
#' \url{https://cran.r-project.org/package=mime}
#'
#' \url{https://salsa.debian.org/debian/media-types}
#'
#' \url{https://www.iana.org/assignments/media-types/}
#'
#' @seealso \code{vignette("media-types", package = "warc")}
#'
#' @examples
#' head(media_type_lookup)
#'
#' subset(media_type_lookup, candidates > 1L)
#'
#' @keywords datasets
"media_type_lookup"
