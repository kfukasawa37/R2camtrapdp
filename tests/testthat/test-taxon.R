## set_taxon(method = "gbif_api"): offline tests with a mocked GBIF response,
## plus an online check against the real API (skipped on CRAN / offline).

taxon_dp <- function(names) {
  dp <- R6_CamtrapDP$new()
  dp$data$observations <- data.frame(scientificName = names)
  dp
}

fake_gbif <- function(url) {
  name <- utils::URLdecode(sub("^.*[?&]name=", "", url))
  body <- switch(name,
    "Felis catus" = '{"usageKey":2435035,"canonicalName":"Felis catus","rank":"SPECIES","status":"ACCEPTED","confidence":99,"matchType":"EXACT","kingdom":"Animalia","phylum":"Chordata","class":"Mammalia","order":"Carnivora","family":"Felidae","genus":"Felis"}',
    "Aves" = '{"usageKey":212,"canonicalName":"Aves","rank":"CLASS","status":"ACCEPTED","confidence":94,"matchType":"EXACT","kingdom":"Animalia","phylum":"Chordata","class":"Aves"}',
    "Mustela" = '{"usageKey":44,"canonicalName":"Chordata","rank":"PHYLUM","matchType":"HIGHERRANK","alternatives":[
       {"usageKey":7884037,"acceptedUsageKey":5218900,"canonicalName":"Mustela","rank":"GENUS","status":"SYNONYM","confidence":92,"matchType":"EXACT","kingdom":"Animalia"},
       {"usageKey":2433922,"canonicalName":"Mustela","rank":"GENUS","status":"ACCEPTED","confidence":92,"matchType":"EXACT","kingdom":"Animalia","phylum":"Chordata","class":"Mammalia","order":"Carnivora","family":"Mustelidae","genus":"Mustela"},
       {"usageKey":4833743,"canonicalName":"Mustella","rank":"GENUS","status":"SYNONYM","confidence":73,"matchType":"FUZZY"}]}',
    "Morus" = '{"usageKey":2984545,"canonicalName":"Morus","rank":"GENUS","status":"ACCEPTED","confidence":97,"matchType":"EXACT","kingdom":"Plantae","family":"Moraceae","genus":"Morus","alternatives":[
       {"usageKey":2480962,"canonicalName":"Morus","rank":"GENUS","status":"ACCEPTED","confidence":96,"matchType":"EXACT","kingdom":"Animalia","phylum":"Chordata","class":"Aves","order":"Suliformes","family":"Sulidae","genus":"Morus"}]}',
    "Corvus" = '{"usageKey":2482468,"canonicalName":"Corvus","rank":"GENUS","status":"ACCEPTED","confidence":92,"matchType":"HIGHERRANK","kingdom":"Animalia","phylum":"Chordata","class":"Aves","order":"Passeriformes","family":"Corvidae","genus":"Corvus","alternatives":[
       {"usageKey":11478882,"canonicalName":"Corvus","rank":"SPECIES","status":"ACCEPTED","confidence":92,"matchType":"EXACT","kingdom":"Animalia","phylum":"Chordata","class":"Aves","order":"Passeriformes","family":"Corvidae","genus":"Corvus"},
       {"usageKey":10978860,"canonicalName":"Corvus","rank":"SPECIES","status":"SYNONYM","confidence":92,"matchType":"EXACT","kingdom":"Animalia"}]}',
    "Vulpes vulpez" = '{"usageKey":5219243,"canonicalName":"Vulpes vulpes","rank":"SPECIES","status":"ACCEPTED","confidence":95,"matchType":"FUZZY"}',
    "Nonexistus name" = '{"confidence":100,"matchType":"NONE"}')
  if (is.null(body)) return(list(status = 500L, text = NULL))
  list(status = 200L, text = body)
}

test_that("gbif_api: exact matches, accepted preferred, misspellings left empty", {
  rm(list = ls(R2camtrapdp:::.ctdp_gbif_cache), envir = R2camtrapdp:::.ctdp_gbif_cache)
  local_mocked_bindings(.ctdp_fetch_text = fake_gbif)
  old <- options(R2camtrapdp.gbif_pause = 0); on.exit(options(old), add = TRUE)
  dp <- taxon_dp(c("Felis catus", "Aves", "Mustela sp.", "Vulpes vulpez",
                   "Nonexistus name", "Felis catus", NA))
  w <- character(0)
  withCallingHandlers(dp$set_taxon(method = "gbif_api"),
                      warning = function(c) { w <<- c(w, conditionMessage(c)); invokeRestart("muffleWarning") })
  tx <- dp$taxonomic
  expect_length(tx, 5)
  ids <- vapply(tx, function(x) if (is.null(x$taxonID)) NA_character_ else x$taxonID, character(1))
  names(ids) <- vapply(tx, `[[`, character(1), "scientificName")
  expect_equal(unname(ids[c("Felis catus", "Aves", "Mustela sp.")]),
               paste0("http://www.gbif.org/species/", c(2435035, 212, 2433922)))
  expect_true(is.na(ids[["Vulpes vulpez"]]))
  expect_true(is.na(ids[["Nonexistus name"]]))
  expect_equal(tx[[2]]$taxonRank, "class")
  expect_equal(tx[[2]]$order, " ")              # as with taxadb
  expect_equal(tx[[3]]$family, "Mustelidae")
  expect_true(any(grepl("did you mean 'Vulpes vulpes'", w, fixed = TRUE)))
  expect_true(any(grepl("taxonID left empty", w, fixed = TRUE)))
})

test_that("gbif_api: Animalia is preferred for names shared with plants", {
  rm(list = ls(R2camtrapdp:::.ctdp_gbif_cache), envir = R2camtrapdp:::.ctdp_gbif_cache)
  local_mocked_bindings(.ctdp_fetch_text = fake_gbif)
  old <- options(R2camtrapdp.gbif_pause = 0); on.exit(options(old), add = TRUE)
  dp <- taxon_dp("Morus")
  dp$set_taxon(method = "gbif_api")
  expect_equal(dp$taxonomic[[1]]$taxonID, "http://www.gbif.org/species/2480962")
  expect_equal(dp$taxonomic[[1]]$family, "Sulidae")
})

test_that("gbif_api: a genus name gives the genus, not a placeholder species", {
  rm(list = ls(R2camtrapdp:::.ctdp_gbif_cache), envir = R2camtrapdp:::.ctdp_gbif_cache)
  local_mocked_bindings(.ctdp_fetch_text = fake_gbif)
  old <- options(R2camtrapdp.gbif_pause = 0); on.exit(options(old), add = TRUE)
  dp <- taxon_dp(c("Corvus", "Corvus sp."))
  dp$set_taxon(method = "gbif_api")
  for (tx in dp$taxonomic) {
    expect_equal(tx$taxonID, "http://www.gbif.org/species/2482468")
    expect_equal(tx$taxonRank, "genus")
  }
})

test_that("gbif_api: failed requests warn and are not cached", {
  rm(list = ls(R2camtrapdp:::.ctdp_gbif_cache), envir = R2camtrapdp:::.ctdp_gbif_cache)
  local_mocked_bindings(.ctdp_fetch_text = function(url) list(status = NA_integer_, text = NULL))
  old <- options(R2camtrapdp.gbif_pause = 0); on.exit(options(old), add = TRUE)
  dp <- taxon_dp("Felis catus")
  expect_warning(expect_warning(dp$set_taxon(method = "gbif_api"), "request failed"),
                 "taxonID left empty")
  expect_length(ls(R2camtrapdp:::.ctdp_gbif_cache), 0)
})

test_that("set_taxon() checks method / taxonDB", {
  dp <- taxon_dp("Felis catus")
  expect_error(dp$set_taxon(taxonDB = "itis", method = "gbif_api"), "gbif' only")
  expect_error(dp$set_taxon(method = "foo"))
})

test_that("gbif_api works against the real GBIF API", {
  skip_on_cran()
  skip_if_offline("api.gbif.org")
  rm(list = ls(R2camtrapdp:::.ctdp_gbif_cache), envir = R2camtrapdp:::.ctdp_gbif_cache)
  dp <- taxon_dp(c("Meles meles", "Mustela", "Aves"))
  dp$set_taxon(method = "gbif_api")
  ids <- vapply(dp$taxonomic, `[[`, character(1), "taxonID")
  expect_equal(ids, paste0("http://www.gbif.org/species/", c(2433875, 2433922, 212)))
})

## set_taxon(method = "taxadb"): the preferred row, with taxadb mocked (no
## database download).

test_that("taxadb: Animalia first, then taxonomic status", {
  rows <- data.frame(scientificName = "Morus",
                     taxonID = c("GBIF:2984545", "GBIF:9999999", "GBIF:2480962"),
                     taxonomicStatus = c("accepted", "synonym", "accepted"),
                     kingdom = c("Plantae", "Animalia", "Animalia"))
  expect_equal(R2camtrapdp:::.ctdp_taxadb_pick(rows)$taxonID, "GBIF:2480962")
  # without a kingdom column, taxonomic status alone decides (as before)
  expect_equal(R2camtrapdp:::.ctdp_taxadb_pick(rows[, -4])$taxonID, "GBIF:2984545")
})

test_that("taxadb: set_taxon() resolves a name shared with a plant to the animal", {
  local_mocked_bindings(
    get_ids = function(names, provider, format) "http://www.gbif.org/species/2436436",
    filter_name = function(names, provider) {
      data.frame(scientificName = c("Morus", "Morus", "Felis catus"),
                 taxonID = c("GBIF:2984545", "GBIF:2480962", "GBIF:2435035"),
                 taxonRank = c("genus", "genus", "species"),
                 taxonomicStatus = "accepted",
                 kingdom = c("Plantae", "Animalia", "Animalia"))
    },
    .package = "taxadb")
  dp <- taxon_dp(c("Morus", "Felis catus"))
  dp$set_taxon(method = "taxadb")
  ids <- vapply(dp$taxonomic, `[[`, character(1), "taxonID")
  expect_equal(ids, paste0("http://www.gbif.org/species/", c(2480962, 2435035)))
})
