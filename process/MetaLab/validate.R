# Reconcile the standalone and combined MetaLab rows with the pinned source.
library(dplyr)
library(jsonlite)
source("R/settings.R")
source("R/validate_bear_schema.R")

raw <- new.env(parent = emptyenv())
load("data_raw/Metalab/metalab-2026.1.Rdata", envir = raw)
source_counts <- fromJSON("data_raw/Metalab/stats.json")
source_effects <- raw$metalab_data %>%
  rename(metalab_dataset = dataset, metalab_method = method,
         metalab_year = year)
standalone <- readRDS("data/MetaLab.rds")
bear <- readRDS("BEAR.rds")
check_bear_schema(bear)

combined <- filter(bear, dataset == "MetaLab")
common <- intersect(names(combined), names(standalone))
between_rows <- standalone$participant_design == "between"
valid_size <- !is.na(standalone$ss)
imputed <- filter(standalone, used_imputed_corr)
expected_imputed_var <- with(imputed, (1 - 3 / (4 * (n_1 - 2)))^2 *
                              (2 * (1 - corr_imputed) / n_1 +
                                 d_calc^2 / (2 * n_1)))

stopifnot(
  source_counts$source_release == raw$metalab_release,
  nrow(standalone) == source_counts$n_effect_sizes,
  n_distinct(standalone$metaid) == source_counts$n_datasets,
  n_distinct(standalone$metaid, standalone$study_ID) == source_counts$n_papers,
  identical(as.list(standalone[names(source_effects)]), as.list(source_effects)),
  nrow(combined) == nrow(standalone),
  isTRUE(all.equal(as.list(combined[common]), as.list(standalone[common]),
                   tolerance = 0)),
  all(combined$z == combined$b / combined$se & is.finite(combined$z)),
  all(combined$z_operator == "="),
  all(with(standalone,
           ss[valid_size & between_rows] == (n_1 + n_2)[valid_size & between_rows])),
  all(with(standalone,
           ss[valid_size & !between_rows] == n_1[valid_size & !between_rows])),
  isTRUE(all.equal(expected_imputed_var, imputed$g_var_calc, tolerance = 1e-12))
)

print(standalone %>% summarise(
  rows = n(), primary_reports = n_distinct(studyid),
  meta_analyses = n_distinct(metaid), finite_z = sum(is.finite(z)),
  imputed_correlation = sum(used_imputed_corr),
  missing_ss = sum(is.na(ss)), missing_year = sum(is.na(year)),
  study_doi_rows = sum(!is.na(doi_study)), meta_doi_rows = sum(!is.na(doi_meta))
), width = Inf)
