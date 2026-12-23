# R2camtrapdp (development version)

## Bug fixes

* `set_st()` now writes the spatial coverage in GeoJSON order: positions are `[longitude, latitude]` and `bbox` is `[west, south, east, north]` (RFC 7946), as Camtrap DP requires. Before, latitude and longitude were swapped. Schema validation (including Frictionless) did not catch this, because the GeoJSON schema checks only that positions are arrays of numbers.

* `set_taxon()` (with taxadb, the default in regular R) now prefers taxa of the kingdom Animalia when a name is shared by an animal and a plant or another kingdom (e.g. *Morus*: gannets and mulberries). Before, the first record by taxonomic status was taken, which could be the plant.

## New features

* `set_taxon()` gains `method = "gbif_api"`, which looks up `taxonID`s with the GBIF species-match API instead of a local taxadb database. No API key or registration is needed, and no large database download. Names are matched exactly and accepted names are preferred, so the result is the same as with taxadb for the GBIF Backbone. A name shared by an animal and a plant (e.g. *Morus*) resolves to the animal with both methods, and a genus name resolves to the genus even where GBIF also holds a placeholder species record of the same name (e.g. *Corvus*). Results are cached for the session, and requests are spaced by `getOption("R2camtrapdp.gbif_pause", 0.2)` seconds. Possible misspellings are reported with GBIF's suggested name.

* The package now runs under webR (R in the browser). Schemas and profiles are downloaded through the browser there, and `set_taxon()` uses `method = "gbif_api"` by default, since taxadb cannot run under webR.

# R2camtrapdp 2.1.0

## Breaking changes

* `create_observations()` no longer silently drops rows that share an `observationID`. With `omitduplicate = TRUE`, only rows identical in every column are removed; if an `observationID` is still shared by different rows (e.g. several species in one image), an error is raised asking for a separate ID per species, sex or life stage (#35).

* `create_observations()` now requires `mediaID` for rows with `observationLevel = "media"`. The previous "either `mediaID` or `eventID`" check, which could be bypassed by omitting an argument, has been removed; event-level rows require neither, as in Camtrap DP (#34, #35).

## New features

* Validation now warns (rule `lineBreak`, severity `"warning"`) when a text value contains a line break. Such values are valid CSV but often break line-based tools and spreadsheets (#35).

## Bug fixes

* `create_deployments()` no longer drops `cameraID` when `cameraModel` is omitted (#34).

* `create_observations()` now accepts `"setup"` and `"calibration"` in `cameraSetupType` (#34).

* `create_deployments()`, `create_media()` and `create_observations()` now accept `NA` in the optional fields `timestampIssues`, `baitUse`, `captureMethod`, `favorite`, `cameraSetupType` and `classificationMethod` (#34).

* `add_contributors()` no longer adds empty contributors for a 0-row table (#34).

* `import_metadata()` no longer fails when the input has no importable properties (#34).

* Thanks to @northfox for reporting and fixing these issues.

## Documentation and tests

* New vignette "Verifying the installation" (English and Japanese) showing how to check conversion to all supported Camtrap DP versions.

* Added a testthat suite covering the table constructors, value-level validation and conversion to Camtrap DP 1.0, 1.0.1, 1.0.2 and the bioacoustics variant, validated in R and with Frictionless (network and Python tests are skipped on CRAN).

# R2camtrapdp 2.0.0

* Initial CRAN submission.