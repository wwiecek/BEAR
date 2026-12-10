# Data from @costello2022decline which were further processed by @yang2024large 
# and made available at 
# [Github](https://github.com/Yefeng0920/replication_EcoEvo_git/blob/main/data/main/main_dat_processed.csv)

library(dplyr)
source("R/doi_lookup.R")
source("R/write_summary.R")
df <- read.csv("data_raw/Yang/data/main_dat_processed.csv")
char_cols <- vapply(df, is.character, logical(1))
df[char_cols] <- lapply(df[char_cols], iconv, from = "", to = "UTF-8",
                        sub = "")
mapping_path <- "doi/CostelloFox/paper_dois.csv"
if (file.exists(mapping_path)) {
  mapping <- read.csv(mapping_path, na.strings = "", colClasses = "character",
                      fileEncoding = "UTF-8")
  stopifnot(!anyNA(mapping$meta.analysis.paper),
            !anyDuplicated(mapping$meta.analysis.paper))
  df <- join_identifiers(df, mapping, "meta.analysis.paper", "doi_meta")
} else {
  df$doi_meta <- NA_character_
}
save_rds_summary(df, "data/CostelloFox.rds")
rm(df)
