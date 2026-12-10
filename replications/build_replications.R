# Combine the processed replication projects and their original results.
library(tidyverse)
source("R/helpers.R")
source("R/write_summary.R")

dtlist <- list()

# Open Science Collab replication project -----

dtlist[["OSC"]] <- readRDS("replications/data/OSC.rds") %>%
  mutate(
    p = T_pval_USE..R.,
    orig.p = T_pval_USE..O.,
    z = sign(T_r..R.) * z_from_p(p),
    orig.z = sign(T_r..O.) * z_from_p(orig.p)
  ) %>%
  transmute(
    metaid = NA,
    studyid = Study.Num,
    doi_replication = doi_replication,
    method = "RCT",
    measure = "r",
    z,
    z_operator = ifelse(p > 0, "=", ">"),
    p,
    b = T_r..R.,
    se = ifelse(!is.na(b) & !is.na(z) & z != 0, abs(b / z), NA_real_),
    year = NA,
    ss = as.numeric(N..R.),
    orig.z,
    orig.z_operator = ifelse(orig.p > 0, "=", ">"),
    orig.p,
    orig.b = T_r..O.,
    orig.se = ifelse(
      !is.na(orig.b) & !is.na(orig.z) & orig.z != 0,
      abs(orig.b / orig.z),
      NA_real_
    ),
    orig.ss = readr::parse_number(as.character(N..O.), na = c("", "NA", "X"))
  ) %>% as_tibble()

# SCORE matched replications -----
score_replications <- readRDS("replications/data/SCORE_replications.rds")

dtlist[["SCORE_replications"]] <- score_replications %>%
  filter(source == "replication") %>%
  left_join(
    score_replications %>%
      filter(source == "original") %>%
      transmute(
        claim_id,
        orig.z = z,
        orig.z_operator = z_operator,
        orig.p = p,
        orig.b = b,
        orig.se = se,
        orig.ss = ss
      ),
    by = "claim_id", relationship = "one-to-one"
  ) %>%
  transmute(
    metaid, studyid, method = NA_character_, measure,
    doi_study, doi_replication,
    z, z_operator, p, b, se, ss, year, source, topic = subset,
    orig.z, orig.z_operator, orig.p, orig.b, orig.se, orig.ss
  )

# Many Labs 2 -----
dtlist[["ManyLabs2"]] <- readRDS("replications/data/ManyLabs2.rds")

# Combine and harmonise -----
replication_columns <- c(
  "dataset", "metaid", "studyid", "doi_meta", "doi_study",
  "doi_replication", "method", "measure", "subset", "z",
  "b", "se", "year", "topic", "ss", "z_operator", "effect_scale", "p",
  "outcome_group", "orig.z", "orig.z_operator", "orig.p",
  "orig.b", "orig.se", "orig.ss", "source"
)

bear_replications <- dtlist %>%
  lapply(function(x) mutate(x, studyid = as.character(studyid))) %>%
  lapply(filter, !is.na(z)) %>%
  bind_rows(.id = "dataset") %>%
  mutate(
    doi_meta = NA_character_,
    outcome_group = NA_character_,
    effect_scale = if_else(measure == "r", "raw", NA_character_),
    measure = recode(measure, r = "correlation"),
    method = tolower(method)
  ) %>%
  select(all_of(replication_columns))

stopifnot(
  identical(as.integer(table(bear_replications$dataset)), c(1592L, 97L, 267L)),
  all(na.omit(bear_replications$orig.z_operator) %in% c("<", "=", ">"))
)
saveRDS(bear_replications, "replications/BEAR_replications.rds")
write_summary(bear_replications, "replications/data_summary/BEAR_replications.md")
