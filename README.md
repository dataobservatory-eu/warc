
<!-- README.md is generated from README.Rmd. Please edit that file -->

# warc

<!-- badges: start -->

[![REPREX](https://img.shields.io/badge/technology-reprex-4EC0E4.svg)](https://reprex.nl/)
[![dataobservatory](https://img.shields.io/badge/ecosystem-dataobservatory.eu-3EA135.svg)](https://github.com/dataobservatory-eu/)
<!-- badges: end -->

The goal of `warc` is to provide tools for reading, inspecting,
validating and extracting the contents of Web ARChive (WARC) files in R,
supporting reproducible research, digital preservation, documentary
description and semantic interoperability.

## Scope

The package focuses on working with existing web archives rather than
creating them. Its development is guided by the WARC format specified in
ISO 28500:2017 and the complementary Web Archive Collection Zipped
(WACZ) specification.

The package is intended to support:

- Structured observation of archived records and their metadata.
- Identification of archived resources, record types and record
  relationships.
- Structural validation and fixity verification.
- Extraction of archived content into the local filesystem while
  preserving its documented provenance.
- Integration with documentary description, digital preservation and
  semantic interoperability workflows.

The initial development concentrates on WARC files, with WACZ support to
be introduced progressively.

## Methodological foundations

The package follows an observation-first approach, distinguishing
information explicitly recorded in an archive from subsequent
observations, interpretations and semantic descriptions.

Its methodological foundations draw on the Open Archival Information
System (OAIS) reference model, Records in Contexts – Foundations of
Archival Description (RiC-FAD), and the Records in Contexts Ontology
(RiC-O).

Particular attention is given to preserving the relationships between
archived records, captured web resources, extracted digital
instantiations and the activities associated with their creation,
capture and subsequent reuse.

## Experimental materials

The companion package
[warcexamples](https://github.com/dataobservatory-eu/warcexamples)
provides documented experimental collections and archival fixtures for
the development, testing and demonstration of web archive processing
workflows.

Successive published states of the experimental collections are
independently captured using Webrecorder tools and deposited in Zenodo
as versioned research deposits with persistent identifiers.

The initial experimental materials originate from the [Dēliņi
Collection](https://demo.reprex.nl/collections/delini/), a progressively
evolving digital collection of photographic records documenting cultural
heritage objects and archival materials.

## Related packages

The package is intended to complement the development of interoperable
documentary workflows using `warcexamples`, `fscontext`, `gitless`,
`dataset`, `ntriples`, `wikibaser` and Betwixt.

## Installation

You can install the development version of `warc` from
[GitHub](https://github.com/dataobservatory-eu/warc) with:

``` r
# install.packages("pak")
pak::pak("dataobservatory-eu/warc")
```

## Development status

The package is under initial development and follows a fixture-driven
development strategy. Functionality, documentation and unit tests are
introduced progressively alongside documented experimental archival
materials.

## Specifications

- [WARC Format 1.1 — ISO
  28500:2017](https://iipc.github.io/warc-specifications/specifications/warc-format/warc-1.1-annotated/)
- [Web Archive Collection Zipped
  (WACZ)](https://specs.webrecorder.net/wacz/)
