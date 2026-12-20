
<!-- README.md is generated from README.Rmd. Please edit that file -->

# warc

<!-- badges: start -->

[![REPREX](https://img.shields.io/badge/technology-reprex-4EC0E4.svg)](https://reprex.nl/)
[![dataobservatory](https://img.shields.io/badge/ecosystem-dataobservatory.eu-3EA135.svg)](https://github.com/dataobservatory-eu/)
[![Codecov test
coverage](https://codecov.io/gh/dataobservatory-eu/warc/graph/badge.svg)](https://app.codecov.io/gh/dataobservatory-eu/warc)
[![R-CMD-check](https://github.com/dataobservatory-eu/warc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/dataobservatory-eu/warc/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The `warc` package provides tools for observing, verifying and
recovering web archives in R, supporting reproducible research, digital
preservation, documentary description and semantic interoperability.

## Installation

Install the package from
[GitHub](https://github.com/dataobservatory-eu/warc):

``` r
# install.packages("pak")
pak::pak("dataobservatory-eu/warc")
```

## Getting started

Observe and verify an existing WACZ archive:

``` r
library(warc)

observation <- observe_wacz("collection.wacz")
observation$inventory

verification <- verify_wacz("collection.wacz")
verification$valid
```

Extract the archival constituents with documented provenance:

``` r
destination <- extract_wacz(
  file = "collection.wacz",
  provenance = TRUE
)
```

Observe a WARC archive and recover its captured web content:

``` r
warc_file <- file.path(destination, "archive", "data.warc.gz")

records <- observe_warc(warc_file)

resources <- extract_warc_content(
  file = warc_file,
  destination = "recovered"
)

head(resources)
```

Recovered resources are arranged in URI-based directory structures, with
supplementary visual representations and unsuccessful HTTP responses
stored separately.

## Scope

The package focuses on working with existing web archives rather than
creating them. It supports:

- Observation of WARC and WACZ archival structures.
- Verification of declared WACZ resource and manifest fixity.
- Extraction of WACZ constituents with optional provenance.
- Recovery of captured web content from uncompressed and gzip-compressed
  WARC archives.
- Extraction of declared representation, provenance, context, reference,
  fixity and rights information.

## Methodological foundations

The package follows an observation-first approach, distinguishing
information explicitly recorded in an archive from subsequent
observations, interpretations and semantic descriptions.

Its methodological foundations draw on the Open Archival Information
System (OAIS) reference model, Records in Contexts – Foundations of
Archival Description (RiC-FAD), the Records in Contexts Ontology
(RiC-O), and the W3C Provenance Ontology (PROV-O).

Particular attention is given to the relationships between archived
records, captured web resources, extracted digital instantiations and
the activities associated with their capture and subsequent reuse.

## Experimental materials

The companion package
[warcexamples](https://github.com/dataobservatory-eu/warcexamples)
develops documented experimental collections and archival fixtures.

Development is guided by successive captures of the [Dēliņi
Collection](https://demo.reprex.nl/collections/delini/), a progressively
evolving digital collection of photographic records documenting cultural
heritage objects and archival materials.

## Related packages

The package complements interoperable documentary workflows developed
with:

- [fscontext](https://fscontext.dataobservatory.eu/) — filesystem
  observation and contextual reconstruction.
- [Betwixt](https://betwixt.dataobservatory.eu/) — semantic
  representation and human review.
- [ntriples](https://github.com/dataobservatory-eu/ntriples) — RDF
  serialisation.

It also complements the development of `gitless`, `dataset` and
`wikibaser`.

## Development status

Version 0.1.0 provides initial observation, verification and content
recovery functionality. Development follows a fixture-driven strategy
using progressively more complex authentic web archives.

Revisit resolution, WARC payload fixity verification, cryptographic
signature verification and full offline replay remain future development
objectives.

## Specifications

- [WARC Format 1.1 — ISO
  28500:2017](https://iipc.github.io/warc-specifications/specifications/warc-format/warc-1.1-annotated/)
- [Web Archive Collection Zipped
  (WACZ)](https://specs.webrecorder.net/wacz/)
