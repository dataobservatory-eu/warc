devtools::load_all()

root <- "D:/_packages/warcexample/data-raw/delini-v010"

fixture <- file.path(root, "dēliņi-collection-v010.wacz")

destination <- extract_wacz(
  fixture,
  provenance = TRUE,
  record_set_label = "Dēliņi Collection v0.1.0"
)

list.files(destination, recursive = TRUE, all.files = TRUE)

provenance_file <- file.path(
  destination, ".warc", "provenance.nt"
)

graph <- rdflib::rdf_parse(
  doc = provenance_file,
  format = "ntriples"
)

turtle_file <- file.path(destination, ".warc", "provenance.ttl")

rdflib::rdf_serialize(
  graph,
  doc = turtle_file,
  format = "turtle",
  namespace = c(
    prov = "http://www.w3.org/ns/prov#",
    rico = "https://www.ica.org/standards/RiC/ontology#",
    dct = "http://purl.org/dc/terms/",
    rdfs = "http://www.w3.org/2000/01/rdf-schema#",
    spdx = "http://spdx.org/rdf/terms#",
    xsd = "http://www.w3.org/2001/XMLSchema#"
  )
)

cat(readLines(turtle_file, encoding = "UTF-8"), sep = "\n")
