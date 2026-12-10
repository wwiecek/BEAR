# Refresh Crossref candidates for the Costello–Fox meta-analysis papers.
# The reviewed paper map is maintained separately from this candidate search.

library(tidyverse)
library(httr2)
source("R/doi_lookup.R")

papers <- read_csv("doi/CostelloFox/paper_dois.csv", show_col_types = FALSE) %>%
  select(meta.analysis.paper, source_year, source_author, source_journal)
stopifnot(!anyDuplicated(papers$meta.analysis.paper))

cache_dir <- "doi/CostelloFox/derived/crossref_v1"
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
mailto <- Sys.getenv("CROSSREF_MAILTO")

for (i in seq_len(nrow(papers))) {
  paper <- papers[i, ]
  cache_path <- file.path(cache_dir, paste0(paper$meta.analysis.paper, ".rds"))
  if (file.exists(cache_path)) next
  year <- paper$source_year
  req <- request("https://api.crossref.org/works") %>%
    req_url_query(
      query.bibliographic = str_c(paper$source_author, paper$source_journal,
                                 year, "meta-analysis", sep = " "),
      query.author = paper$source_author,
      `query.container-title` = paper$source_journal,
      filter = str_glue("type:journal-article,from-pub-date:{year - 1}-01-01,",
                        "until-pub-date:{year + 1}-12-31"),
      rows = 15
    )
  if (nzchar(mailto)) req <- req %>% req_url_query(mailto = mailto)
  Sys.sleep(crossref_delay())
  response <- identifier_request(req)
  stopifnot(is.list(response$message$items))
  saveRDS(response$message$items, cache_path)
}
