# Reconcile the standalone and combined MetaLab rows with the pinned source.
library(dplyr)
library(jsonlite)
source("R/settings.R")
source("R/validate_bear_schema.R")

raw <- new.env(parent = emptyenv())
load("data_raw/Metalab/metalab-2026.1.Rdata", envir = raw)
source_counts <- fromJSON("data_raw/Metalab/stats.json")
source_effects <- raw$metalab_data %>%
  rename(metalab_dataset = dataset) %>%
  select(-year)
standalone <- readRDS("data/MetaLab.rds")
retained <- intersect(names(source_effects), names(standalone))
bear <- readRDS("BEAR.rds")
check_bear_schema(bear)

combined <- filter(bear, dataset == "MetaLab")
common <- intersect(names(combined), names(standalone))
between_rows <- standalone$participant_design == "between"
valid_size <- !is.na(standalone$ss)
uses_imputation <- !is.na(standalone$imputed_corr)
imputed <- standalone[uses_imputation, ]
source_d <- source_effects$d_calc[uses_imputation]
source_var <- source_effects$g_var_calc[uses_imputation]
expected_imputed_var <- with(imputed, (1 - 3 / (4 * (n_1 - 2)))^2 *
                              (2 * (1 - imputed_corr) / n_1 +
                                 source_d^2 / (2 * n_1)))

stopifnot(
  source_counts$source_release == raw$metalab_release,
  nrow(standalone) == source_counts$n_effect_sizes,
  n_distinct(standalone$metaid) == source_counts$n_datasets,
  n_distinct(source_effects$short_name, source_effects$study_ID) ==
    source_counts$n_papers,
  identical(standalone$estimate_id,
            paste(source_effects$short_name, source_effects$unique_row, sep = ":")),
  identical(as.list(standalone[retained]), as.list(source_effects[retained])),
  identical(standalone$b, source_effects$g_calc),
  identical(standalone$se, sqrt(source_effects$g_var_calc)),
  nrow(combined) == nrow(standalone),
  isTRUE(all.equal(as.list(combined[common]), as.list(standalone[common]),
                   tolerance = 0)),
  all(combined$z == combined$b / combined$se & is.finite(combined$z)),
  all(combined$z_operator == "="),
  all(combined$measure == "smd" & combined$effect_scale == "smd"),
  all(is.na(combined$method) & is.na(combined$subset)),
  sum(uses_imputation) == 494L,
  identical(imputed$imputed_corr, source_effects$corr_imputed[uses_imputation]),
  all(with(standalone,
           ss[valid_size & between_rows] == (n_1 + n_2)[valid_size & between_rows])),
  all(with(standalone,
           ss[valid_size & !between_rows] == n_1[valid_size & !between_rows])),
  isTRUE(all.equal(expected_imputed_var, source_var, tolerance = 1e-12))
)

print(standalone %>% summarise(
  rows = n(), primary_reports = n_distinct(studyid),
  meta_analyses = n_distinct(metaid), finite_z = sum(is.finite(z)),
  imputed_correlation = sum(!is.na(imputed_corr)),
  missing_ss = sum(is.na(ss)), missing_year = sum(is.na(year)),
  study_doi_rows = sum(!is.na(doi_study)), meta_doi_rows = sum(!is.na(doi_meta))
), width = Inf)
