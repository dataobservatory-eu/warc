#' Map Bibliographic Roles to Schema.org Predicates
#'
#' @param role A character vector of MARC relator codes.
#' @return A character vector of Schema.org predicate IRIs.
#' @keywords internal
#' @noRd

person_role_predicate <- function(role) {
  mapping <- c(
    aut = "author",
    cre = "creator",
    cur = "contributor",
    com = "contributor",
    edt = "editor",
    trl = "translator",
    pbl = "publisher"
  )

  predicates <- unname(mapping[role])
  predicates[is.na(predicates)] <- "contributor"

  paste0("https://schema.org/", predicates)
}
