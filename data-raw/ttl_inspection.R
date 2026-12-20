# Load the current development implementation -----------------------------

devtools::load_all()

# Create synthetic extraction resources -----------------------------------

destination <- tempfile("wacz-", tmpdir = tempdir())
dir.create(destination)

source <- tempfile(fileext = ".wacz")
writeBin(charToRaw("Example package"), source)

started_at <- Sys.time()

extracted_file <- file.path(destination, "index.html")
writeBin(charToRaw("<html>Example</html>"), extracted_file)

completed_at <- Sys.time()

# Materialise extraction provenance ---------------------------------------

provenance_file <- warc:::write_extraction_provenance(
  source = source,
  destination = destination,
  extracted_files = extracted_file,
  activity_id = "urn:example:extraction:1",
  started_at = started_at,
  completed_at = completed_at,
  record_set_id = "urn:example:record-set:1",
  record_set_label = "Experimental collection",
  curator_id = "urn:example:agent:1"
)

# Parse the generated RDF graph -------------------------------------------

graph <- rdflib::rdf_parse(
  doc = provenance_file,
  format = "ntriples"
)

# Serialise into human-readable Turtle ------------------------------------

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

# Inspect the materialised provenance -------------------------------------

cat(readLines(turtle_file, encoding = "UTF-8"), sep = "\n")
