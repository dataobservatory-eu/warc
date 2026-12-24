
<!-- README.md is generated from README.Rmd. Please edit that file -->

# warc

<!-- badges: start -->

[![REPREX](https://img.shields.io/badge/technology-reprex-4EC0E4.svg)](https://reprex.nl/)
[![dataobservatory](https://img.shields.io/badge/ecosystem-dataobservatory.eu-3EA135.svg)](https://github.com/dataobservatory-eu/)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25465900.svg)](https://doi.org/10.5281/zenodo.25465900)
[![Codecov test
coverage](https://codecov.io/gh/dataobservatory-eu/warc/graph/badge.svg)](https://app.codecov.io/gh/dataobservatory-eu/warc)
[![R-CMD-check](https://github.com/dataobservatory-eu/warc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/dataobservatory-eu/warc/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The `warc` package provides tools for observing, verifying, recovering
and writing web archives in R. It supports reproducible and archivable
research workflows, digital preservation, documentary description and
semantic interoperability.

The package connects computational research environments with
established archival formats and facilitates the preparation of
self-describing information packages.

## Installation

Install the package from
[GitHub](https://github.com/dataobservatory-eu/warc):

``` r
# install.packages("pak")
pak::pak("dataobservatory-eu/warc")
```

## Reading web archives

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

The recovered resources include the photographic representation captured
from the website.

<img src="C:/Users/DanielAntal/AppData/Local/Temp/RtmpUHKppL/warc-content-781425441ed5/content/demo.reprex.nl/collections/delini-minimal/assets/farmhouse.jpg" alt="" width="30%" />

The photograph is a low-resolution representation published on the
experimental website, rather than the original photographic file.

For further information, see:

- [Getting Started with Web
  Archives](https://warc.dataobservatory.eu/articles/intro.html).
- [Understanding Web
  Archives](https://warc.dataobservatory.eu/articles/understanding.html).

## Writing web archives

The package can assemble local digital resources and their associated
metadata into an uncompressed WARC 1.1 archive. This allows research
outputs, documentary collections and their accompanying metadata to be
packaged for preservation, exchange and subsequent reuse.

### Prepare a collection manifest

We use a temporary copy of the bundled website files to demonstrate the
preparation of a collection without modifying the original example
materials.

``` r
collection_root <- tempfile("collection-")
dir.create(collection_root)

file.copy(
  list.files(
    warc_example("delini-minimal"),
    full.names = TRUE
  ),
  collection_root,
  recursive = TRUE
)
#> [1] TRUE TRUE TRUE TRUE
```

A collection manifest enumerates the local resources, proposes media
types and provides a basis for reviewing resource identifiers.

``` r
manifest <- create_warc_manifest(
  collection_root = collection_root,
  prefix = "https://demo.reprex.nl/collections/delini-minimal/"
)
#> Collection root: C:/Users/DanielAntal/AppData/Local/Temp/RtmpUHKppL/collection-781466b6156b
#> Relative root: collection-781466b6156b

knitr::kable(manifest)
```

| rel_path | extension | media_type | identifier |
|:---|:---|:---|:---|
| about.html | html | text/html | <https://demo.reprex.nl/collections/delini-minimal/about.html> |
| assets/farmhouse.jpg | jpg | image/jpeg | <https://demo.reprex.nl/collections/delini-minimal/assets/farmhouse.jpg> |
| index.html | html | text/html | <https://demo.reprex.nl/collections/delini-minimal/index.html> |
| style.css | css | text/css | <https://demo.reprex.nl/collections/delini-minimal/style.css> |

Resource identifiers should be reviewed before packaging. Existing
identifiers can be retained, and new identifiers can be assigned where
necessary.

See:

- [Preparing Collections and Identifying
  Resources](https://warc.dataobservatory.eu/articles/manifest.html).
- [Media Type
  Identification](https://warc.dataobservatory.eu/articles/media_types.html).

### Assemble the information package

The inventory describes the constituent resources. Collection-level
description and assembly provenance are generated alongside the
inventory and can be enriched before packaging.

``` r
collection_id <- "https://demo.reprex.nl/collections/delini-minimal/"

inventory <- create_inventory(
  manifest,
  identifier = collection_id,
  title = "Minimal Dēliņi Collection"
)
```

The generated metadata are stored as RDF N-Triples in the
`warc_metadata_assembly` directory.

``` r
list.files(
  file.path(collection_root, "warc_metadata_assembly")
)
#> [1] "description.nt" "inventory.nt"   "provenance.nt"
```

The metadata distinguish the collection, its constituent resources and
the activity associated with their packaging.

### Write and verify the archive

``` r
written_archive <- write_warc(
  file = tempfile(fileext = ".warc"),
  resources = manifest,
  identifier = collection_id,
  description = "Experimental Dēliņi Collection archive"
)

written_verification <- verify_warc(written_archive)

table(written_verification$block_valid, useNA = "always")
#> 
#> TRUE <NA> 
#>    8    0
table(written_verification$payload_valid, useNA = "always")
#> 
#> TRUE <NA> 
#>    4    4
```

The original resources are not modified during packaging. Documentary
resource identifiers are retained, while technical WARC record
identifiers are assigned where necessary.

## Scope

The package supports four complementary activities:

- **Observation:** inspection of WARC and WACZ archival structures,
  captured pages, indexes and recorded metadata.
- **Verification:** verification of supported declared WACZ resource and
  manifest digests, and WARC block and payload digests.
- **Recovery:** extraction of WACZ constituents and recovery of captured
  web content from uncompressed and gzip-compressed WARC archives.
- **Writing and assembly:** manifest-driven packaging of local resources
  and associated metadata into WARC 1.1 archives.

The package also provides access to recorded representation, provenance,
context, reference, fixity and rights information.

The current writing profile supports `warcinfo`, `resource` and
`metadata` records. It is designed for archival packaging rather than
web harvesting, crawling or browser-based capture.

## Methodological foundations

The package follows an observation-first approach, distinguishing
information explicitly recorded in an archive from subsequent
observations, interpretations and semantic descriptions.

Its methodological foundations draw on the [Open Archival Information
System (OAIS)](https://www.iso.org/standard/87471.html) reference model,
[Records in Contexts – Foundations of Archival Description
(RiC-FAD)](https://www.ica.org/standards/RiC/), the [Records in Contexts
Ontology (RiC-O)](https://www.ica.org/standards/RiC/ontology), and the
[W3C Provenance Ontology (PROV-O)](https://www.w3.org/TR/prov-o/).

Particular attention is given to the relationships between archived
records, captured web resources, recovered digital instantiations and
the activities associated with their capture, packaging and subsequent
reuse.

Archivability complements reproducibility by supporting the
preservation, identification, verification and exchange of research
materials independently of their original computational environment.

## Experimental materials

The companion project
[warcexamples](https://github.com/dataobservatory-eu/warcexamples)
develops documented experimental collections and archival fixtures.

Development is guided by successive captures of the [Dēliņi
Collection](https://demo.reprex.nl/collections/delini/), a progressively
evolving digital collection of photographic records documenting cultural
heritage objects and archival materials.

## Related packages

The package complements interoperable research and documentary workflows
developed with:

- [dataset](https://dataset.dataobservatory.eu/) — interoperable
  research datasets and semantic metadata.
- [fscontext](https://fscontext.dataobservatory.eu/) — filesystem
  observation and contextual reconstruction.
- [Betwixt](https://betwixt.dataobservatory.eu/) — semantic
  representation and human review.
- [ntriples](https://github.com/dataobservatory-eu/ntriples) — RDF
  serialisation.

It also complements the development of `gitless` and `wikibaser`.

## Development status

Version 0.1.3 extends the initial observation, verification and recovery
functionality with manifest-driven WARC writing, media type
identification and information package assembly.

Development follows a fixture-driven strategy using progressively more
complex authentic web archives and controlled archival round-trip tests.

Revisit resolution, broader payload verification, cryptographic
signature verification and unified content recovery remain areas of
further development.

Web harvesting, browser-based capture and full offline replay are
outside the current implementation scope.

## Specifications

- [WARC Format 1.1 — ISO
  28500:2017](https://iipc.github.io/warc-specifications/specifications/warc-format/warc-1.1-annotated/)
- [Web Archive Collection Zipped
  (WACZ)](https://specs.webrecorder.net/wacz/)

## How to cite

To cite the software and the accompanying experimental research dataset,
please use the following references:

Antal D (2026). *warc: Observation, Verification and Recovery of Web
Archives*. <doi:10.5281/zenodo.25465900>
<https://doi.org/10.5281/zenodo.25465900>. R package version 0.1.3,
<https://warc.dataobservatory.eu/>.

Antal D (2026). “Dēliņi Collection: Experimental Web Archives in WARC
1.0, WARC 1.1 and WACZ Formats.” <doi:10.5281/zenodo.25466831>
<https://doi.org/10.5281/zenodo.25466831>.

BibTeX entries can be obtained in R with:

``` r
toBibtex(citation("warc"))
```

The experimental web archives are persistently available through
[Zenodo](https://doi.org/10.5281/zenodo.25466831).
