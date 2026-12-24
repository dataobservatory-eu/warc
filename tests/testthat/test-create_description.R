devtools::document()
devtools::load_all()

description <- create_description(
  identifier = "https://example.org/collection",
  title = "Example collection",
  description = "A curated reference collection.",
  creator = person(
    "Josiah", "Carberry",
    role = c("aut", "cur"),
    comment = c(ORCID = "0000-0002-1825-0097")
  ),
  publisher = person("Example Press"),
  year = "2026",
  manifest = manifest
)

cat(description, sep = "\n")
