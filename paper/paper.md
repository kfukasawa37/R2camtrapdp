---
title: 'R2camtrapdp: Converting heterogeneous camera-trap and acoustic datasets into Camera Trap Data Packages (Camtrap DP)'
tags:
  - R
  - camera trap
  - bioacoustics
  - Camtrap DP
  - Frictionless Data
  - FAIR data
  - biodiversity informatics
  - data standard
authors:
  - name: Kana Terayama
    orcid: 0000-0001-6935-7233
    corresponding: true
    affiliation: 1
  - name: Keita Fukasawa
    orcid: 0000-0002-9563-457X
    affiliation: 1
affiliations:
  - name: National Institute for Environmental Studies (NIES), Tsukuba, Japan
    index: 1
    ror: 02hw5fp67
date: 7 December 2026
bibliography: paper.bib
---

# Summary

Camera trapping and passive acoustic monitoring produce large, heterogeneous
tabular datasets whose column names, date/time formats, taxonomic fields and
missing-value conventions differ from project to project, hampering reuse and
aggregation. The Camera Trap Data Package (Camtrap DP) provides a community
standard, built on Frictionless Data, for exchanging and archiving such data
[@Bubnicki2024]. However, converting an existing, idiosyncratic spreadsheet into
a *valid* Camtrap DP remains a manual, error-prone task.

`R2camtrapdp` is an R package that converts heterogeneous camera-trap and acoustic spreadsheets into valid
Camtrap DP data packages. It is **schema-driven**: the required fields, data
types, constraints (`required`, `unique`, `enum`, range, `pattern`,
datetime `format`) and the primary/foreign-key relations between tables are read
directly from the official Frictionless table schemas and package profile of the
chosen Camtrap DP version, rather than being hard-coded. As a result it supports
multiple Camtrap DP versions (1.0, 1.0.1, 1.0.2) and schema variants — including
the proposed bioacoustics (audio) variant [@Wiel2026] — without code changes, and accommodates
project-specific custom columns.

The package follows a four-step workflow: (i) derive typed, constraint-aware
shell tables from the version's schema; (ii) map the user's columns, coerce
types (e.g. writing datetimes in each table's required format) and validate at
the value level against schema constraints and key relations, returning a tidy
*issue table* that reports, for each problem, the source resource, field, row,
violated rule, offending value, severity and a message; (iii) assemble the data
package (`deployments`, `media`, `observations` and a conformant
`datapackage.json`, with custom columns embedded as inline extended field
definitions); and (iv) optionally re-validate the written package with the
Frictionless framework, parsing the report back into R. Taxonomic coverage
(GBIF/ITIS/NCBI `taxonID` URIs) is resolved via `taxadb` [@Norman2020].

# Statement of need

Camera traps and autonomous recording units are central to contemporary wildlife
monitoring, and both the volume of data and the number of contributing projects
are growing rapidly [@Burton2015]. Within each data type (i.e., camera-trap and autonomous-recording data), however, datasets differ from project to project in their column names, date/time formats, taxonomic fields, and conventions for missing values. Making camera-trap data, and likewise acoustic data, FAIR and machine-readable [@Wilkinson2016] therefore requires conformance to a shared standard for each data type: Camtrap DP for camera-trap data [@Bubnicki2024] and its proposed bioacoustics variant for acoustic data [@Wiel2026].

Much camera-trap and acoustic data, however, never passes through a
data-management platform. It is recorded in field notebooks and spreadsheets
whose structure was designed by each project long before Camtrap DP existed.
For these data owners, producing a valid Camtrap DP means hand-mapping dozens of
fields, reformatting timestamps with explicit UTC offsets, assigning taxonomic
identifiers and repeatedly validating the data against the Camtrap DP schema. `R2camtrapdp` lets
researchers who hold such legacy or bespoke spreadsheets produce a validated
Camtrap DP from their own data in R, which is widely used by ecologists
for analysis. The package is intended for ecologists and
biodiversity-informatics practitioners preparing camera-trap or acoustic data
for publication in data papers and repositories such as GBIF.

# State of the field

A growing ecosystem of software *reads*, *manipulates*, *visualizes* and
*analyses* Camtrap DP. The R package `camtrapdp` [@camtrapdp] reads, filters,
merges and writes existing packages, and `camtraptor` [@camtraptor] explores
and visualizes them. Data-management platforms such as Agouti [@Casaer2019; @AgoutiExport]
and Trapper [@Frauendorf2026] *export* Camtrap DP from the databases they manage. Established camera-trap
tooling such as `camtrapR` [@Niedballa2016] focuses on image management and
ecological analysis (occupancy, activity) rather than Camtrap DP authoring, and
the generic `frictionless` R package [@frictionless] provides Frictionless
building blocks (reading and writing packages and table schemas) but no
Camtrap-DP-aware conversion or validation workflow.

`R2camtrapdp` fills a different niche: rather than reading, analyzing or exporting existing Camtrap DP packages, it focuses on converting heterogeneous project spreadsheets into standards-compliant Camtrap DP datasets. We therefore chose to build a separate package rather than contribute to existing ones. The
`camtrapdp` package assumes its input is already a valid package and is
organized around that object; adding schema-driven construction, value-level
validation of user data and the bioacoustics variant would substantially widen
its scope. Conversely, `frictionless` is deliberately standard-agnostic, while
our workflow needs Camtrap-DP-specific knowledge (the package profile's
required metadata, cross-table keys, taxonomic identifiers). `R2camtrapdp`
complements both: its output is a standard Camtrap DP that can be read
directly by `camtrapdp` and `camtraptor`.

# Software design

The central design decision is that **the schema is data, not code**. Earlier
versions of `R2camtrapdp` hard-coded the fields and rules of Camtrap DP 1.0, so
every revision of the standard required code changes. In the current design, a
`TableSchema` R6 class fetches the official Frictionless table schema for a
given resource and version (or any user-supplied schema URL or object), caches
it locally, and derives from it everything the package needs: the column set
and types of an empty "shell" table, type coercion rules, constraint checks,
primary and foreign keys and missing-value tokens. A companion
`MetadataProfile` class parses the package profile (a JSON Schema) to derive
the required top-level metadata. Supporting a new Camtrap DP release or a
different variant, such as the bioacoustics variant (which renames `camera*`
fields to `device*`, adds recording-specific fields and uses fractional-second
timestamps), therefore requires only different schema and profile URLs.

The trade-off is a dependency on schemas being reachable when a data package is built and a
more abstract code base. We mitigate the former with local caching and by
accepting local schema files. A second trade-off concerns validation. We
re-implemented in R the checks that can be derived from the table schema
(`required`, `unique`, `enum`, range, length, `pattern`, datetime `format`,
silent type loss during coercion) and the package profile, plus primary- and
foreign-key integrity. These run quickly, without Python, and report problems
against the user's data frame, including the offending value. However, the
reference validator for Camtrap DP is the Python Frictionless framework, which
additionally checks GeoJSON validity and the physical structure of the written
files. Rather than duplicating it, `R2camtrapdp` calls Frictionless as an
optional final step and parses its report into the same issue-table format, so
users see one consistent representation of all problems.

Taxonomic coverage is a second design choice. The Camtrap DP `taxonomic`
metadata requires a `taxonID` for each recorded taxon, which is tedious to
assign by hand. `R2camtrapdp`
uses `taxadb` [@Norman2020] to resolve taxonIDs from scientific names using taxonomic backbones such as GBIF, ITIS or NCBI. Resolved names also populate the
higher classification (kingdom to genus). Names that cannot be matched are left
without a `taxonID` and reported with a warning, which also flags stray
whitespace, a common cause of failed matches.

The public interface is the `R6_CamtrapDP` class, whose methods register
metadata and tables, check relations and metadata, write the package and run
the Frictionless validation. For backward compatibility, the convenience
constructors of earlier releases (`create_deployments()`, `create_media()`,
`create_observations()`) and the method names of `R6_CamtrapDP` were kept
unchanged; new functionality was added only as new functions, methods and
arguments, so existing user scripts continue to run. Packages generated for all supported Camtrap DP releases (1.0, 1.0.1 and 1.0.2) and for both the camera-trap and bioacoustics schema variants were verified with the Frictionless validator during development. Since release 2.1.0, the package includes an automated testthat suite that rebuilds and validates example packages for each supported version and variant.

# Research impact statement

Camtrap DP, an open standard for the FAIR exchange and archiving of camera-trap data, is increasingly adopted: it is exported by data-management platforms such as Agouti and Trapper, recommended by GBIF for publishing camera-trap data [@Reyserhove2023], and already used to distribute published datasets [e.g. @Fukasawa2025]. As adoption spreads, more and more studies will need to convert existing project data into the standard, creating a growing demand for tools that support data conversion, validation, and publication workflows.

`R2camtrapdp` provides a practical workflow for researchers and data managers who need to convert heterogeneous camera-trap and acoustic datasets into Camtrap DP. By automating schema-driven table construction, validation, taxonomic resolution, and package generation, the package reduces the effort required to prepare Camtrap DP datasets for publication and reuse. The package has been developed to support camera-trap and acoustic-monitoring projects adopting the Camtrap DP standard. The package is available on CRAN, where it passes checks on all
supported platforms, and ships example datasets and vignettes (in English and
Japanese) for both camera-trap and acoustic workflows. These features lower the barrier to publishing monitoring datasets within the Camtrap DP ecosystem. The package has already been used to prepare the Camtrap DP dataset associated with the Snapshot Japan 2024 project. The resulting dataset paper is currently under review.

# Availability and documentation

`R2camtrapdp` is released under the MIT license. This paper describes
version 2.1.0. The stable version is available from CRAN (`install.packages("R2camtrapdp")`;
doi:10.32614/CRAN.package.R2camtrapdp) and the development version from
GitHub (<https://github.com/kfukasawa37/R2camtrapdp>). All exported functions
are documented in the R help pages. Vignettes walk through converting
multi-camera and single-camera datasets, using the bioacoustics variant, the
schema-driven design, and verifying an installation against all supported
Camtrap DP versions; the last three are also provided in Japanese. Bug reports
and contributions are welcome through the GitHub issue tracker.

# AI usage disclosure

Generative AI (Anthropic's Claude, used through the Claude Code tool between June and November 2026) was used to assist the refactoring of the
package into its schema-driven architecture, to draft documentation, vignettes, tests and examples, and to draft parts of this paper. The model used in the later stages of development and for this paper was Claude Opus 5.5; the specific model versions used in earlier stages were not systematically recorded. All AI-assisted code and text were reviewed and edited by the authors. Correctness was verified by validating packages produced for all supported Camtrap DP versions and the bioacoustics variant with the Frictionless reference validator, by running the package's automated testthat suite, examples and vignettes, by `R CMD check` on multiple platforms before CRAN submission, and by applying the package to the real Snapshot Japan 2024 dataset.

# Acknowledgements

This work was supported by JSPS KAKENHI Grant Number 24K03133. We thank the Camtrap DP team and the TDWG community for their development of and contributions to the Camtrap DP standard. We also thank GitHub user northfox
for reporting and fixing bugs in the package.

# References
