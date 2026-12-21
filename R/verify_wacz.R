#' Verify the fixity of a Web Archive Collection (WACZ)
#'
#' Compare declared resource sizes and SHA-256 checksums with
#' independently observed characteristics of materialised resources.
#'
#' Verification does not establish archival authenticity,
#' cryptographic signature validity or full WACZ conformance.
#'
#' @param file Path to a local WACZ file.
#'
#' @return A named list containing resource-level and manifest-level
#'   verification results. Missing verification evidence is
#'   represented by NA.
#'
#' @seealso
#' [observe_wacz()] for observing package structure and declarations,
#' [extract_wacz()] for materialising package constituents, and
#' [extract_warc_fixity()] for extracting record-level fixity declarations.
#'
#' @importFrom digest digest
#' @export
#'
#' @examples
#' file <- warc_example("delini-minimal.wacz")
#'
#' verification <- verify_wacz(file)
#'
#' # Examine resource-level verification results.
#' verification$resources
#'
#' # Examine the overall fixity verification result.
#' verification$valid

verify_wacz <- function(file) {
  # Observe declarations independently of materialisation.
  observation <- observe_wacz(file)
  resources <- observation$datapackage$resources

  if (!is.data.frame(resources) ||
    !all(c("path", "bytes", "hash") %in% names(resources))) {
    stop("Missing resource declarations.", call. = FALSE)
  }

  # Materialise temporarily without generating extraction provenance.
  # Remove temporary resources when verification finishes.
  destination <- extract_wacz(file)

  on.exit(unlink(destination, recursive = TRUE), add = TRUE)

  # Compute fixity evidence from original materialised bytes.
  sha256 <- function(path) {
    paste0("sha256:", digest(path, algo = "sha256", file = TRUE))
  }

  # Match declared paths against the observed package inventory.
  # Never resolve an arbitrary manifest path on the filesystem.
  resources$exists <- resources$path %in%
    observation$inventory$Name[!endsWith(observation$inventory$Name, "/")]

  resources$observed_bytes <- NA_real_
  resources$observed_hash <- NA_character_

  for (i in which(resources$exists)) {
    path <- file.path(destination, resources$path[i])

    resources$observed_bytes[i] <- file.size(path)
    resources$observed_hash[i] <- sha256(path)
  }

  # Preserve declarations alongside independently observed evidence.
  resources$size_valid <- resources$bytes == resources$observed_bytes
  resources$hash_valid <- resources$hash == resources$observed_hash

  resources$valid <- resources$exists &
    resources$size_valid &
    resources$hash_valid

  # Verify the original manifest bytes, not reserialised JSON.
  manifest <- observation$datapackage_digest

  manifest_hash <- sha256(
    file.path(destination, "datapackage.json")
  )

  declared_hash <- NA_character_
  manifest_valid <- NA
  signed_hash_consistent <- NA

  if (!is.null(manifest$hash)) {
    declared_hash <- manifest$hash

    manifest_valid <- identical(
      manifest$path, "datapackage.json"
    ) && identical(declared_hash, manifest_hash)
  }

  # Compare signed hash declarations without claiming that
  # the cryptographic signature itself has been verified.
  if (!is.null(manifest$signedData$hash) &&
    !is.null(manifest$hash)) {
    signed_hash_consistent <- identical(
      manifest$signedData$hash,
      manifest$hash
    )
  }

  # Summarise fixity verification using three-valued logic.
  # FALSE indicates a failed check; NA indicates missing evidence.
  resources_valid <- if (nrow(resources)) {
    all(resources$valid)
  } else {
    NA
  }

  valid <- resources_valid & manifest_valid

  list(
    file = observation$file,
    resources = resources,
    resources_valid = resources_valid,
    manifest = list(
      declared_hash = declared_hash,
      observed_hash = manifest_hash,
      valid = manifest_valid
    ),
    signed_hash_consistent = signed_hash_consistent,
    signature_verified = NA,
    valid = valid
  )
}
