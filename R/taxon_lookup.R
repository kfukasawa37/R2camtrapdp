## Taxon look-up back ends used by R6_CamtrapDP$set_taxon().
##
## Both back ends return the same table (one row per input name):
##   sciname.clean, taxonID (full URI or NA), taxonRank, kingdom, phylum,
##   class, order, family, genus
## so that set_taxon() produces identical output with either of them.

#' Cache of GBIF species-match results (per name, per session)
#' @keywords internal
.ctdp_gbif_cache <- new.env(parent = emptyenv())

#' URI prefix used for GBIF taxonIDs (same as taxadb's `format = "uri"`)
#' @keywords internal
.ctdp_gbif_uri <- "http://www.gbif.org/species/"

#' Empty look-up result for a set of names
#' @keywords internal
.ctdp_taxon_empty <- function(names) {
  na <- rep(NA_character_, length(names))
  tibble::tibble(sciname.clean = names, taxonID = na, taxonRank = na,
                 kingdom = na, phylum = na, class = na, order = na,
                 family = na, genus = na)
}

#' Pick the preferred taxadb row for one name
#'
#' Animalia first (when taxadb returns a `kingdom` column), then
#' `taxonomicStatus`.
#' @param rows The taxadb rows for one scientific name.
#' @keywords internal
.ctdp_taxadb_pick <- function(rows) {
  not_animal <- if ("kingdom" %in% names(rows)) {
    !(rows$kingdom %in% "Animalia")
  } else {
    rep(FALSE, nrow(rows))
  }
  rows[order(not_animal, rows$taxonomicStatus), , drop = FALSE][1, ]
}

#' Look up taxa in a local taxadb database
#'
#' Picks, for each name, the first row with taxa of the kingdom Animalia first
#' (camera traps and sound recorders record animals; e.g. Morus is both a
#' genus of gannets and of mulberries), then ordered by `taxonomicStatus`
#' (`accepted` < `doubtful` < `synonym`), as in R2camtrapdp <= 2.1.0.
#' @param names Cleaned scientific names (unique).
#' @param taxonDB `"gbif"`, `"itis"` or `"ncbi"`.
#' @keywords internal
.ctdp_taxon_lookup_taxadb <- function(names, taxonDB) {
  uritemplate <- sub("[0-9].*$", "", taxadb::get_ids("Homo sapiens", taxonDB, format = "uri"))
  tab <- taxadb::filter_name(names, taxonDB) %>%
    dplyr::group_by(scientificName) %>%
    tidyr::nest() %>%
    dplyr::mutate(data2 = purrr::map(data, .ctdp_taxadb_pick)) %>%
    dplyr::select(-data) %>%
    tidyr::unnest(cols = data2)
  colnames(tab)[1] <- "sciname.clean"
  tab <- tibble::tibble(sciname.clean = names) %>%
    dplyr::left_join(tab, by = "sciname.clean")
  # Unmatched names return NA from taxadb; keep taxonID as NA (avoid a bogus
  # "<uri>NA") so the empty taxonID is omitted from the output.
  raw <- tab$taxonID
  out <- .ctdp_taxon_empty(names)
  out$taxonID <- ifelse(is.na(raw), NA_character_,
                        paste0(uritemplate, sub("^.*\\:", "", raw)))
  for (f in c("taxonRank", "kingdom", "phylum", "class", "order", "family", "genus")) {
    if (f %in% names(tab)) out[[f]] <- as.character(tab[[f]])
  }
  out
}

#' Match one name against the GBIF Backbone with the species-match API
#'
#' Calls `https://api.gbif.org/v1/species/match?verbose=true` (no API key
#' needed) and keeps only candidates whose canonical name is **exactly** the
#' requested name (also when GBIF answers with `matchType` `HIGHERRANK`, as it
#' does for genus names), preferring a rank that fits the number of words in
#' the name (so that a genus name gives the genus, not a placeholder species
#' record such as "Corvus spec"), then taxa of the kingdom Animalia (camera traps and
#' sound recorders record animals: e.g. `Morus` is the gannets, not the
#' mulberries), then `ACCEPTED`, then `DOUBTFUL`, then synonyms, then the
#' highest confidence. This mirrors the exact-name matching of taxadb, and
#' misspelt names are left unmatched instead of being silently corrected.
#' @param name A cleaned scientific name.
#' @return A list with `ok` (request succeeded), `row` (one-row tibble or
#'   `NULL` when there is no exact match) and `suggestion` (canonical name of
#'   the best fuzzy match, if any).
#' @keywords internal
.ctdp_gbif_match_one <- function(name) {
  url <- paste0("https://api.gbif.org/v1/species/match?verbose=true&name=",
                utils::URLencode(name, reserved = TRUE))
  res <- tryCatch(.ctdp_fetch_text(url), error = function(e) list(status = NA_integer_))
  if (!identical(as.integer(res$status), 200L)) {
    return(list(ok = FALSE, row = NULL, suggestion = NULL))
  }
  js <- jsonlite::fromJSON(res$text, simplifyVector = FALSE)
  cands <- c(list(js), js$alternatives %||% list())
  # A genus name comes back as matchType HIGHERRANK, while the EXACT
  # alternatives can be placeholder records of rank SPECIES (e.g. "Corvus
  # spec" for Corvus). So HIGHERRANK counts when the canonical name is the
  # requested name itself, and a rank that fits the number of words is
  # preferred (one word: genus or higher; two: species; three: below species).
  exact <- Filter(function(x) {
    (x$matchType %||% "") %in% c("EXACT", "HIGHERRANK") && !is.null(x$usageKey) &&
      identical(tolower(x$canonicalName %||% ""), tolower(name))
  }, cands)
  suggestion <- NULL
  if (identical(js$matchType, "FUZZY") && !is.null(js$canonicalName)) {
    suggestion <- js$canonicalName
  }
  if (!length(exact)) return(list(ok = TRUE, row = NULL, suggestion = suggestion))
  status_rank <- vapply(exact, function(x) {
    switch(x$status %||% "", ACCEPTED = 1, DOUBTFUL = 2, 3)
  }, numeric(1))
  conf <- vapply(exact, function(x) as.numeric(x$confidence %||% 0), numeric(1))
  animal <- vapply(exact, function(x) identical(x$kingdom, "Animalia"), logical(1))
  words <- length(strsplit(name, " ", fixed = TRUE)[[1]])
  infra <- c("SPECIES", "SUBSPECIES", "VARIETY", "FORM")
  fits <- vapply(exact, function(x) {
    r <- x$rank %||% ""
    if (words == 1) !(r %in% infra) else if (words == 2) r == "SPECIES" else r %in% infra[-1]
  }, logical(1))
  best <- exact[[order(!fits, !animal, status_rank, -conf)[1]]]
  g <- function(k) if (is.null(best[[k]])) NA_character_ else as.character(best[[k]])
  row <- tibble::tibble(
    sciname.clean = name,
    taxonID = paste0(.ctdp_gbif_uri, best$usageKey),
    taxonRank = tolower(g("rank")),
    kingdom = g("kingdom"), phylum = g("phylum"), class = g("class"),
    order = g("order"), family = g("family"), genus = g("genus"))
  list(ok = TRUE, row = row, suggestion = NULL)
}

#' Look up taxa with the GBIF species-match API
#'
#' Sends one request per name, sequentially, with a short pause between
#' requests (option `R2camtrapdp.gbif_pause`, seconds, default `0.2`) to keep
#' the load on the GBIF servers low. Successful results are cached per name for
#' the R session, so repeated calls of `set_taxon()` do not query GBIF again.
#' @param names Cleaned scientific names (unique).
#' @keywords internal
.ctdp_taxon_lookup_gbif_api <- function(names) {
  out <- .ctdp_taxon_empty(names)
  pause <- getOption("R2camtrapdp.gbif_pause", 0.2)
  failed <- character(0)
  suggest <- character(0)
  queried <- FALSE
  for (i in seq_along(names)) {
    nm <- names[i]
    key <- tolower(nm)
    hit <- .ctdp_gbif_cache[[key]]
    if (is.null(hit)) {
      if (queried && pause > 0) Sys.sleep(pause)
      hit <- .ctdp_gbif_match_one(nm)
      queried <- TRUE
      if (isTRUE(hit$ok)) assign(key, hit, envir = .ctdp_gbif_cache)
    }
    if (!isTRUE(hit$ok)) { failed <- c(failed, nm); next }
    if (!is.null(hit$suggestion)) suggest[nm] <- hit$suggestion
    if (!is.null(hit$row)) out[i, names(hit$row)[-1]] <- hit$row[, -1]
  }
  if (length(failed)) {
    warning(sprintf("set_taxon(): the GBIF API request failed for %d name(s) (check the internet connection); taxonID left empty: %s.",
                    length(failed), paste(sprintf("'%s'", failed), collapse = ", ")),
            call. = FALSE)
  }
  if (length(suggest)) {
    warning(sprintf("set_taxon(): possible misspelling(s), not matched exactly in the GBIF Backbone: %s.",
                    paste(sprintf("'%s' (did you mean '%s'?)", names(suggest), suggest),
                          collapse = ", ")),
            call. = FALSE)
  }
  out
}
