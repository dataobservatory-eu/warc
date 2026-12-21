#' Describe an observed digital instantiation
#'
#' Express file location and independently observed SHA-256
#' fixity information using RiC-O, PROV-O and SPDX.
#'
#' @param id IRI or blank node identifying the instantiation.
#' @param path Path to the observed file.
#' @param checksum_id IRI or blank node identifying the checksum.
#'
#' @return A character vector of RDF N-Triples.
#' @importFrom ntriples n_triple n_triples
#' @importFrom digest digest
#' @keywords internal
#' @noRd

warc_instantiation_triples <- function(id, path, checksum_id) {
  rico <- "https://www.ica.org/standards/RiC/ontology#"
  prov <- "http://www.w3.org/ns/prov#"
  spdx <- "http://spdx.org/rdf/terms#"

  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  hash <- digest(path, algo = "sha256", file = TRUE)

  n_triples(c(
    n_triple(id, "a", paste0(rico, "Instantiation")),
    n_triple(id, "a", paste0(prov, "Entity")),
    n_triple(id, paste0(prov, "atLocation"), path),
    n_triple(id, paste0(spdx, "checksum"), checksum_id),
    n_triple(checksum_id, "a", paste0(spdx, "Checksum")),
    n_triple(
      checksum_id, paste0(spdx, "algorithm"),
      paste0(spdx, "checksumAlgorithm_sha256")
    ),
    n_triple(
      checksum_id, paste0(spdx, "checksumValue"), hash
    )
  ))
}
