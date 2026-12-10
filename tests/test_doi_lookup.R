# Offline regression tests for identifier parsing, retries, caching and joins.
# Run from the project root with Rscript --vanilla tests/test_doi_lookup.R.

library(tidyverse)
library(httr2)
source("R/doi_lookup.R")
source("process/reference_doi_helpers.R")

items <- list(
  list(DOI = "10.1/first", score = 8.5, title = list("Some article")),
  list(DOI = "10.1/best", score = 12.5, title = list("The right article")),
  list(DOI = "10.1/tie", score = 12.5, title = list("Another article")))
selected <- crossref_candidates(items, "The right article")
# This fixture reproduces the old simplified-JSON ranking and overlap formula.
old_items <- jsonlite::fromJSON(jsonlite::toJSON(items, auto_unbox = TRUE))
old <- tibble(doi = old_items$DOI, crossref_score = old_items$score,
              candidate_title = map_chr(old_items$title, ~ .x[[1]])) %>%
  mutate(title_overlap = map_dbl(candidate_title,
                                 ~ title_overlap("The right article", .x))) %>%
  slice_max(crossref_score, n = 1, with_ties = FALSE)
stopifnot(identical(old, select(selected, all_of(names(old)))),
          is.na(crossref_candidates(list())$doi),
          is.na(crossref_candidates(list(list(DOI = "10.1/x", score = 1)))$
                  candidate_title))
med <- list(list(source = "MED", id = "123", doi = "10.1/x"))
stopifnot(epmc_identifier(med, "doi")$pmid == "123",
          epmc_identifier(med, "pmid")$doi == "10.1/x",
          is.na(epmc_identifier(list(), "doi")$pmid),
          is.na(epmc_identifier(list(list(source = "PMC", id = "123")),
                               "doi")$pmid),
          crossref_delay("") == 1.1,
          crossref_delay("maintainer@example.org") == 0.4)

# Same-title working papers and other journals must not win on search score.
article <- list(DOI = "10.1257/app.123", score = 10,
  title = list("An article: evidence from a trial"),
  `container-title` = list("American Economic Journal: Applied Economics"),
  type = "journal-article", author = list(list(family = "Smith")),
  published = list(`date-parts` = list(list(2017L))),
  `published-print` = list(`date-parts` = list(list(2018L))))
working <- modifyList(article, list(DOI = "10.3386/w123", score = 100,
                                    type = "report", `container-title` = list()))
other <- modifyList(article, list(DOI = "10.1257/pol.123", score = 90,
  `container-title` = list("American Economic Journal: Economic Policy")))
other$`container-title` <- list("American Economic Journal: Economic Policy")
other_author <- article
other_author$author <- list(list(family = "Jones"))
ranked <- crossref_candidates(list(working, other, article),
  "An article: evidence from a trial", "AEJ: Applied Economics", 2018L,
  "Jane Smith", "^10\\.1257/app\\.")
stopifnot(ranked$doi == article$DOI, ranked$status == "matched",
          ranked$decision == "auto_accept", ranked$year_match,
          ranked$author_match)
stopifnot(crossref_candidates(list(working), "An article: evidence from a trial",
  "AEJ: Applied Economics", 2018L, "Jane Smith")$decision == "no_match",
  crossref_candidates(list(other), "An article: evidence from a trial",
    "AEJ: Applied Economics", 2018L, "Jane Smith")$decision == "no_match")
# A source author may be a co-author, so disagreement is retained as a
# diagnostic but does not veto otherwise strong bibliographic evidence.
coauthor <- crossref_candidates(list(other_author),
  "An article: evidence from a trial", "AEJ: Applied Economics", 2018L,
  "Jane Smith")
stopifnot(coauthor$decision == "auto_accept", !coauthor$author_match)
short <- modifyList(article, list(title = list("An article")))
short$title <- list("An article")
stopifnot(crossref_candidates(list(short), "An article: evidence from a trial",
  "AEJ: Applied Economics", 2018L, "Jane Smith")$decision == "auto_accept")

# All candidate authors, online-first dates, spelling variants, and damaged
# punctuation are part of the generic matching contract.
variant <- modifyList(article, list(
  DOI = "10.1257/app.456", title = list("An article evidence-from a trial"),
  published = list(`date-parts` = list(list(2017L))),
  `published-online` = list(`date-parts` = list(list(2019L)))))
variant$author <- list(list(given = "Jane", family = "Doe"),
                       list(given = "Jane", family = "Smith"))
variant_result <- crossref_candidates(list(variant),
  "AN ARTICLE: EVIDENCE FROM A TRIAL", "AEJ: Applied Economics", 2018L,
  "Jane Smith", source_doi = "10.3386/w123")
stopifnot(variant_result$decision == "auto_accept",
          variant_result$author_match, variant_result$year_match,
          variant_result$title_similarity >= 0.88,
          length(strsplit(variant_result$candidate_authors, "; ")[[1]]) == 2)
same_doi <- crossref_candidates(list(article), article$title[[1]],
  "AEJ: Applied Economics", 2018L, "Jane Smith", source_doi = article$DOI)
stopifnot(same_doi$decision == "auto_accept", same_doi$year_match)
ordinary_replacement <- crossref_candidates(list(variant),
  "AN ARTICLE: EVIDENCE FROM A TRIAL", "AEJ: Applied Economics", 2018L,
  "Jane Smith", source_doi = "10.9999/old-record")
stopifnot(ordinary_replacement$decision == "auto_accept")

# Among plausible bibliographic matches, title similarity precedes author and
# Crossref relevance score.
exact_title <- modifyList(article, list(DOI = "10.1257/app.exact", score = 1,
  title = list("The evaluation of cash transfer programme outcomes in rural Kenya")))
near_title <- modifyList(exact_title, list(DOI = "10.1257/app.near", score = 100,
  title = list("The evaluation of cash transfer programme outcomes in urban Kenya")))
exact_title$title <- list("The evaluation of cash transfer programme outcomes in rural Kenya")
near_title$title <- list("The evaluation of cash transfer programme outcomes in urban Kenya")
title_ranked <- crossref_candidates(list(near_title, exact_title),
  "The evaluation of cash transfer programme outcomes in rural Kenya",
  "AEJ: Applied Economics", 2018L, "Jane Smith")
stopifnot(title_ranked$doi == exact_title$DOI,
          title_ranked$title_similarity > 0.99)

# Full-reference parsing and ranking tolerate common citation formatting while
# retaining false-positive candidates for review.
metadata <- reference_metadata(c(
  "Díaz-García A, et al. Negative and Positive Affect Regulation. J Med Internet Res. 2021;23(2):e21335.",
  "Muntingh, A. (2016). Quality of life after self-management training. Br J Psychiatry, 58(7), 504-512.",
  "Lintvedt OK, Griffiths KM, Sorensen K, Østvik AR, Wang CE, Eisemann M, et al. Evaluating the effectiveness and efficacy of unguided internet-based self-help intervention for the prevention of depression: A randomized controlled trial. Clinical Psychology and Psychotherapy. 2013;20(1):10-27.",
  "Titov, N., Andrews, G., Davies, M., McIntyre, K., Robinson, E., & Solley, K. Internet treatment for depression: a randomized controlled trial comparing clinician vs. technician assistance. PLoS One, 5(6), e10939."))
stopifnot(identical(metadata$source_journal,
                    c("J Med Internet Res", "Br J Psychiatry",
                      "Clinical Psychology and Psychotherapy", "PLoS One")),
          identical(metadata$source_year, c(2021L, 2016L, 2013L, NA_integer_)),
          normalise_journal("J Med Internet Res") ==
            normalise_journal("Journal of Medical Internet Research"),
          normalise_journal("Br J Psychiatry") ==
            normalise_journal("British Journal of Psychiatry"))

jmir <- modifyList(article, list(
  DOI = "10.2196/21335", title = list(
    "<scp>Negative</scp> and Positive Affect Regulation"),
  `container-title` = list("Journal of Medical Internet Research"),
  published = list(`date-parts` = list(list(2020L))),
  `published-online` = list(`date-parts` = list(list(2021L)))))
jmir$title <- list("<scp>Negative</scp> and Positive Affect Regulation")
jmir$`container-title` <- list("Journal of Medical Internet Research")
stopifnot(crossref_candidates(list(jmir),
  "Negative and Positive Affect Regulation", "J Med Internet Res", 2021L,
  "Díaz-García")$status == "matched")

final <- modifyList(article, list(DOI = "10.1000/final", score = 5,
  title = list("Internet therapy for depression: a randomized trial"),
  `container-title` = list("British Journal of Psychiatry")))
final$title <- list("Internet therapy for depression: a randomized trial")
final$`container-title` <- list("British Journal of Psychiatry")
preprint <- modifyList(final, list(DOI = "10.2196/preprints.1", score = 100,
  type = "posted-content", `container-title` = list()))
preprint$`container-title` <- list()
stopifnot(crossref_candidates(list(preprint, final),
  "Internet therapy for depression: a randomized trial", "Br J Psychiatry",
  2018L, "Smith")$doi == "10.1000/final")

false_positive <- modifyList(article, list(DOI = "10.1001/jama.wrong",
  title = list("Treatment of depression in primary care"),
  `container-title` = list("JAMA")))
false_positive$title <- list("Treatment of depression in primary care")
false_positive$`container-title` <- list("JAMA")
for (source_title in c(
  "Barrett 2001 treatment of depression in elderly primary care patients",
  "Muntingh 2016 quality of life after self-management training",
  "Mukhtar 2011 effectiveness of group cognitive behavior therapy",
  "Reneses 2013 a new time limited psychotherapy for BPD")) {
  stopifnot(crossref_candidates(list(false_positive), source_title, "JAMA",
    2001L, "Barrett")$status != "matched")
}

# A temporary failure and rate limit both retry before returning the payload.
payload <- charToRaw('{"message":{"items":[]}}')
mock <- list(response(503, headers = list("Retry-After" = "0")),
             response(429, headers = list("Retry-After" = "0")),
             response(200, headers = list("Content-Type" = "application/json"),
                      body = payload))
local({
  # Mock the transport: httr2's public response mock bypasses its retry loop.
  attempts <- 0L
  testthat::local_mocked_bindings(req_perform1 = function(...) {
    attempts <<- attempts + 1L
    mock[[attempts]]
  }, .package = "httr2")
  stopifnot(lookup_crossref("test")$status == "no_match")
  stopifnot(attempts == 3L)
})
with_mocked_responses(list(response(200,
  headers = list("Content-Type" = "application/json"),
  body = charToRaw('{}'))), {
  stopifnot(inherits(try(lookup_crossref("test"), silent = TRUE), "try-error"))
})

# Resume skips successful and empty results, but retries failed requests.
test_env <- new.env(parent = globalenv())
sys.source("R/doi_lookup.R", envir = test_env)
calls <- 0L
test_env$lookup_crossref <- function(query, source_title) {
  calls <<- calls + 1L
  if (query == "broken") stop("temporary failure")
  crossref_candidates(if (query == "empty") list() else items, source_title)
}
cache_path <- tempfile(fileext = ".rds")
papers <- tibble(query = c("ok", "empty", "broken"))
first <- test_env$lookup_identifiers(papers, cache_path)
stopifnot(nrow(first) == 3L, calls == 3L,
          first$status[first$query == "broken"] == "error")
test_env$lookup_crossref <- function(query, source_title) {
  calls <<- calls + 1L
  crossref_candidates(items, source_title)
}
second <- test_env$lookup_identifiers(papers, cache_path)
stopifnot(calls == 4L, nrow(second) == 3L,
          identical(filter(first, query != "broken"),
                    filter(second, query != "broken")))
third <- test_env$lookup_identifiers(papers, cache_path)
stopifnot(calls == 4L, identical(second, third))
subset <- test_env$lookup_identifiers(tibble(query = "empty"), cache_path)
stopifnot(calls == 4L, nrow(subset) == 1L, subset$query == "empty")
stopifnot(inherits(try(test_env$lookup_identifiers(
  tibble(query = "empty", source_journal = "A new journal"), cache_path),
  silent = TRUE), "try-error"))
unlink(cache_path)

# Author and year remain available to screen searches without a journal.
metadata_env <- new.env(parent = globalenv())
sys.source("R/doi_lookup.R", envir = metadata_env)
received <- NULL
metadata_env$lookup_crossref <- function(query, source_title,
  source_journal, source_year, source_author, source_doi_pattern,
  source_doi) {
  received <<- list(source_year = source_year,
                    source_author = source_author)
  crossref_candidates(list(), source_title)
}
metadata_cache <- tempfile(fileext = ".rds")
invisible(metadata_env$lookup_identifiers(tibble(query = "Smith 2018 example",
  source_title = "Example", source_year = 2018L,
  source_author = "Smith"), metadata_cache))
stopifnot(identical(received$source_year, 2018L),
          identical(received$source_author, "Smith"))
stopifnot(inherits(try(metadata_env$lookup_identifiers(tibble(
  query = "Smith 2018 example", source_title = "Example",
  source_year = 2019L, source_author = "Smith"), metadata_cache),
  silent = TRUE), "try-error"))
unlink(metadata_cache)

original <- tibble(id = c(2L, 1L, 2L), value = c(Inf, NA, -Inf))
lookup <- tibble(id = c(1, 2), doi = c("a", "b"))
joined <- join_identifiers(original, lookup, "id", "doi")
stopifnot(identical(joined[names(original)], original),
          identical(joined$doi, c("b", "a", "b")),
          identical(join_identifiers(joined, lookup, "id", "doi"), joined))
conflict <- tibble(id = c(1, 1), doi = c("a", "b"))
stopifnot(inherits(try(join_identifiers(original, conflict, "id", "doi"),
                       silent = TRUE), "try-error"),
          inherits(try(join_identifiers(joined, mutate(lookup, doi = "x"),
                                         "id", "doi"), silent = TRUE), "try-error"))
cat("Identifier lookup regression tests passed.\n")
