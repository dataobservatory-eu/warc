#' Describe Packaging Software Agents
#'
#' @param subject The packaging activity IRI.
#' @return A character vector of N-Triples statements.
#' @importFrom ntriples n_triple n_triples
#' @importFrom utils packageVersion
#' @keywords internal
#' @noRd

software_agent_triples <- function(subject) {
  prov <- "http://www.w3.org/ns/prov#"
  schema <- "https://schema.org/"

  software <- data.frame(
    agent = c("_:software_r", "_:software_warc"),
    name = c("R", "warc"),
    version = c(
      as.character(getRversion()),
      as.character(packageVersion("warc"))
    ),
    url = c(
      "https://www.r-project.org/",
      "https://warc.dataobservatory.eu/"
    )
  )

  statements <- lapply(seq_len(nrow(software)), function(i) {
    agent <- software$agent[i]

    c(
      n_triple(subject, paste0(prov, "wasAssociatedWith"), agent),
      n_triple(agent, "a", paste0(prov, "SoftwareAgent")),
      n_triple(agent, paste0(schema, "name"), software$name[i]),
      n_triple(
        agent, paste0(schema, "softwareVersion"),
        software$version[i]
      ),
      n_triple(agent, paste0(schema, "url"), software$url[i])
    )
  })

  n_triples(unlist(statements, use.names = FALSE))
}
