library(tidyverse)
source("R/write_summary.R")
source("R/doi_lookup.R")

exercise <- read_csv("data_raw/Bartos/data/data_processed.csv") %>%
  mutate(
    measure_detailed = case_when(
      effect_size_type %in% c("SMD (Hedge's g)", "SMD (Hedges'g)") ~
        "SMD (Hedges' g)",
      effect_size_type %in% c("Cohen's d", "SMD (Cohen's d)") ~
        "SMD (Cohen's d)",
      effect_size_type == "SMD (Hedges’ d/Cohen's d)" ~
        "SMD", # ambiguous source label; Hedges' d is non-standard
      TRUE ~ effect_size_type
    )
  )
# The reference identifies the source meta-analysis, not a primary trial.
exercise$doi <- extract_doi(exercise$reference)
exercise$doi_scope <- "meta-analysis"
reviewed_dois <- read_csv("doi/Bartos/reviewed_dois.csv",
                          col_types = cols(.default = col_character())) %>%
  select(reference, doi)
if (file.exists("doi/Bartos/final/doi_mapping.rds")) {
  reviewed_dois <- readRDS("doi/Bartos/final/doi_mapping.rds") %>%
    select(reference, doi) %>%
    rows_upsert(reviewed_dois, by = "reference")
}
exercise <- join_identifiers(exercise, reviewed_dois, "reference", "doi")
save_rds_summary(rename(exercise, doi_meta = doi), file = "data/Bartos.rds")
