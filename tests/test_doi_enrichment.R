# Offline checks for DOI extraction and exact, resumable PMID batch lookup.
library(tidyverse)
library(httr2)
source("R/doi_lookup.R")

stopifnot(identical(extract_doi(c(
  "https://doi.org/10.1234/ABC.", "doi: 10.1234/a(2).", "(10.1234/a)",
  NA_character_, "no identifier")),
  c("10.1234/abc", "10.1234/a(2)", "10.1234/a", NA_character_, NA_character_)))

test_env <- new.env(parent = globalenv())
sys.source("R/doi_lookup.R", envir = test_env)
calls <- 0L
test_env$identifier_request <- function(req) {
  calls <<- calls + 1L
  list(hitCount = 2L, resultList = list(result = list(
    list(source = "MED", id = "2", title = "No DOI"),
    list(source = "MED", id = "1", doi = "10.1234/ABC", title = "Article"))))
}
cache_path <- tempfile(fileext = ".rds")
first <- test_env$lookup_pmids(c("1", "2", "3", "1"), cache_path)
stopifnot(nrow(first) == 3L, calls == 1L, first$doi[1] == "10.1234/abc",
          all(is.na(first$doi[2:3])), all(first$status[2:3] == "no_match"))
second <- test_env$lookup_pmids(c("1", "2", "3"), cache_path)
stopifnot(calls == 1L, identical(first, second))
# Wrong-source or unexpected IDs must fail before any mapping is saved.
for (item in list(list(source = "PMC", id = "4"),
                  list(source = "MED", id = "999"))) {
  test_env$identifier_request <- function(req) {
    list(hitCount = 1L, resultList = list(result = list(item)))
  }
  stopifnot(inherits(try(test_env$lookup_pmids("4", cache_path), silent = TRUE),
                    "try-error"), identical(readRDS(cache_path), first))
}
unlink(cache_path)
cat("DOI enrichment tests passed.\n")

# Legacy Wiley identifiers contain literal angle brackets, not HTML tags.
legacy <- "10.1002/(SICI)1098-108X(199809)24:2<125::AID-EAT2>3.0.CO;2-G"
stopifnot(extract_doi(paste0("https://doi.org/", legacy)) == tolower(legacy),
          extract_doi("<https://doi.org/10.1234/abc>") == "10.1234/abc")

source("process/reference_doi_helpers.R")
# Full-reference keys distinguish publications sharing a source study label.
rows <- tibble(metaid = "a", study = "Smith, 2000",
               reference = c("First paper", "Second paper"), b = c(1, 2))
lookup <- mutate(rows, doi = c("10.1234/first", "10.1234/second"))
joined <- join_identifiers(rows, lookup,
                          c("metaid", "study", "reference"), "doi")
stopifnot(identical(rows, joined[names(rows)]),
          identical(joined$doi, lookup$doi))

# Full-citation screening must retain supplied DOIs and withhold weak matches.
ref_env <- new.env(parent = globalenv())
sys.source("R/doi_lookup.R", envir = ref_env)
sys.source("process/reference_doi_helpers.R", envir = ref_env)
ref_env$lookup_identifiers <- function(papers, cache_path) {
  stopifnot(identical(papers$source_year, c(2020L, 2021L)))
  papers %>% mutate(source_doi = NA_character_,
    doi = c("10.1234/good", "10.1234/wrong"),
    candidate_title = "Exercise and memory", candidate_journal = "Test Journal",
    candidate_author = "Smith", candidate_year = c(2020L, NA_integer_),
    candidate_type = "journal-article", status = c("matched", "review"))
}
papers <- tibble(reference = c(
  "Smith (2020). Exercise and memory. Test Journal.",
  "Smith (2021). Exercise and memory. Test Journal.", "Source reference"),
  source_doi = c(NA_character_, NA_character_, "10.1234/source"))
matched <- ref_env$lookup_reference_dois(papers, tempfile())
stopifnot(identical(matched$doi, c("10.1234/good", NA_character_,
                                  "10.1234/source")),
          identical(matched$review, c(FALSE, TRUE, FALSE)),
          matched$candidate_doi[2] == "10.1234/wrong")
cat("Full-reference screening tests passed.\n")
