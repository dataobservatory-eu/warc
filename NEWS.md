# warc 0.1.2

- Add `warc_example()` and a bundled authentic WACZ archive
  for reproducible examples and offline testing.
- Add `read_wacz_pages()` and `read_wacz_index()` to inspect
  page inventories and capture indexes.
- Add `verify_warc()` for SHA-1 and SHA-256 block and payload
  fixity verification.
- Refactor RDF provenance generation into reusable internal
  helpers for digital instantiations, activities and captured
  resource states.
- Introduce experimental RDF provenance generation for
  WARC content recovery.
- Add the *Getting Started with Web Archives* and
  *Understanding Web Archives* vignettes.
- Extend executable examples, automated tests and pkgdown
  documentation.
  
# warc 0.1.0

Initial release of the R package for observation, verification and recovery of web archives.

- Observe WARC and WACZ archives without modifying their contents.
- Extract WACZ package constituents with optional RiC-O and PROV-O provenance.
- Verify WACZ resource and manifest fixity using declared checksums.
- Recover captured web content while preserving URI-based directory structures and separating supplementary visual representations and unsuccessful HTTP responses.
- Extract declared archival metadata following an OAIS-inspired organisation.
- Support uncompressed and gzip-compressed WARC archives.

The initial implementation was tested against synthetic fixtures and an authentic capture of the Dēliņi Collection v0.1.0.

Revisit resolution, WARC payload fixity verification, cryptographic signature verification and full offline replay remain future development objectives.
