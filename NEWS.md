
# warc 0.1.3

## Archival writing and collection preparation

- Introduce `write_warc()` for creating uncompressed WARC 1.1
  archives containing warcinfo, resource and metadata records.
- Add `create_warc_manifest()` for preparing editable resource
  manifests from curated collection directories.
- Support manual, path-based, namespace-based and UUID-based
  resource identification.
- Separate documentary resource identification from technical
  WARC record identification and local storage arrangements.
- Support direct packaging of reviewed collection manifests.
- Bundle the original Dēliņi minimal collection files for
  reproducible archival writing examples.

## Information package assembly

- Add `create_inventory()` for describing identified resources
  and their media types in N-Triples.
- Add `create_description()` for collection-level descriptions,
  resource membership and bibliographic agent associations.
- Add `create_provenance()` for documenting packaging activities,
  responsible agents and observed software versions.
- Support ORCID and ROR identifiers supplied through R person
  objects, bibliographic roles and RiC-O holder relationships.
- Introduce the reserved `warc_metadata_assembly/` directory
  for preparing information package metadata.
- Include inventory, description, provenance and optional
  curator-supplied rights metadata as WARC metadata records.
- Finalise packaging provenance while preserving the original
  activity identifier and start timestamp.

## Media types

- Add `guess_media_type()` for filename-based media type inference.
- Introduce the curated `media_type_lookup` dataset, reconciling
  mappings from mime and Debian against the IANA registry.

## Archive inspection and recovery

- Add `inspect_archive()` for vectorised archive inspection.
- Add `list_archives()` for identifying constituent WARC archives.
- Introduce the experimental format-independent
  `extract_content()` interface, pending full implementation.

## Documentation and testing

- Add the Preparing Collections and Identifying Resources vignette.
- Document media type inference and the curated lookup dataset.
- Extend automated tests for collection preparation, resource
  identification, metadata assembly and archival writing.
- Test byte-preserving archival round trips using the bundled
  Dēliņi minimal collection.
- Test embedded metadata integrity, provenance continuity,
  destination protection and failed packaging operations.
- Isolate filesystem-writing examples and tests from bundled
  reference collections.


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
