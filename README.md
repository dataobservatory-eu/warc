
<!-- README.md is generated from README.Rmd. Please edit that file -->

# warc

<!-- badges: start -->

[![REPREX](https://img.shields.io/badge/technology-reprex-4EC0E4.svg)](https://reprex.nl/)
[![dataobservatory](https://img.shields.io/badge/ecosystem-dataobservatory.eu-3EA135.svg)](https://github.com/dataobservatory-eu/)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25465901.svg)](https://doi.org/10.5281/zenodo.25465901)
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

The package includes an authentic web archive of the [minimal Dēliņi
Collection website](https://demo.reprex.nl/collections/delini-minimal/),
consisting of two HTML pages, a stylesheet and a photograph.

The bundled archive was created with ArchiveWeb.page and contains
captured web resources, supplementary visual representations and
archival metadata.

### Observe and verify the archive

``` r
library(warc)

wacz_file <- warc_example("delini-minimal.wacz")

observation <- observe_wacz(wacz_file)
observation$inventory
#>                      Name Length                Date
#> 1       pages/pages.jsonl   1211 2026-12-21 16:56:00
#> 2    archive/data.warc.gz 245274 2026-12-21 16:56:00
#> 3       indexes/index.cdx   4117 2026-12-21 16:56:00
#> 4        datapackage.json    829 2026-12-21 16:56:00
#> 5 datapackage-digest.json    677 2026-12-21 16:56:00

verification <- verify_wacz(wacz_file)
verification$valid
#> [1] TRUE
```

### Inspect the captured pages

``` r
pages <- read_wacz_pages(wacz_file)
pages$pages[, c("url", "ts")]
#>                                                            url
#> 1 https://demo.reprex.nl/collections/delini-minimal/about.html
#> 2 https://demo.reprex.nl/collections/delini-minimal/index.html
#>                         ts
#> 1 2026-12-21T15:59:56.897Z
#> 2 2026-12-21T15:59:54.980Z
```

### Extract the archival constituents

``` r
destination <- extract_wacz(
  file = wacz_file,
  provenance = TRUE
)
#> Extraction provenance written to: C:/Users/DanielAntal/AppData/Local/Temp/Rtmp2R3M8U/wacz-35cc7988334d/.warc/provenance.nt

warc_file <- file.path(destination, "archive", "data.warc.gz")

record_verification <- verify_warc(warc_file)

table(record_verification$block_valid, useNA = "always")
#> 
#> TRUE <NA> 
#>   16    1
table(record_verification$payload_valid, useNA = "always")
#> 
#> TRUE <NA> 
#>    9    8
```

### Recover the captured website

``` r
resources <- extract_warc_content(warc_file)

knitr::kable(
  resources[, c("relative_path", "media_type", "bytes")]
)
```

| relative_path | media_type | bytes |
|:---|:---|---:|
| content/demo.reprex.nl/collections/delini-minimal/about.html | text/html | 1127 |
| content/demo.reprex.nl/collections/delini-minimal/assets/farmhouse.jpg | image/jpeg | 25438 |
| content/demo.reprex.nl/collections/delini-minimal/index.html | text/html | 431 |
| content/demo.reprex.nl/collections/delini-minimal/style.css | text/css | 164 |
| errors/demo.reprex.nl/favicon.ico | text/html | 1251 |
| thumbnails/demo.reprex.nl/collections/delini-minimal/about.png | image/png | 24124 |
| thumbnails/demo.reprex.nl/collections/delini-minimal/index.png | image/png | 17452 |
| views/demo.reprex.nl/collections/delini-minimal/about.png | image/png | 101333 |
| views/demo.reprex.nl/collections/delini-minimal/index.png | image/png | 115760 |

The recovered resources include the original photographic representation
captured from the website.

<img src="C:/Users/DanielAntal/AppData/Local/Temp/Rtmp2R3M8U/warc-content-35cc26c6dbe/content/demo.reprex.nl/collections/delini-minimal/assets/farmhouse.jpg" alt="" width="50%" />

The photograph is a low-resolution representation published on the
experimental website, rather than the original photographic file.

For a more detailed introduction, see:

- [Getting Started with Web
  Archives](https://warc.dataobservatory.eu/articles/intro.html).
- [Understanding Web
  Archives](https://warc.dataobservatory.eu/articles/understanding.html).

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

## How to cite

To cite the software and the accompanying experimental research dataset,
please use the following references:

Antal D (2026). *warc: Observation, Verification and Recovery of Web
Archives*. R package version 0.1.2, <https://warc.dataobservatory.eu/>.

Antal D (2026). “Dēliņi Collection: Experimental Web Archives in WARC
1.0, WARC 1.1 and WACZ Formats.” <doi:10.5281/zenodo.25466831>
<https://doi.org/10.5281/zenodo.25466831>.

BibTeX entries can be obtained in R with:

``` r
toBibtex(citation("warc"))
```

The experimental web archives are persistently available through
[Zenodo](https://doi.org/10.5281/zenodo.25466831).
