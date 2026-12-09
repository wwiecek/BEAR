# Build the EUCTR dictionary from its definitions and saved standalone dataset.

library(readr)
source("R/dataset_dictionary.R")

dictionary <- read_csv("doc/datasets/EUCTR_dictionary.csv", show_col_types = FALSE)
public <- readRDS("data/euctr.rds")

category_vars <- c(
  "study_type", "phase", "efficacy", "randomisation_raw", "allocation",
  "randomisation", "controlled", "open_label", "single_blind", "double_blind",
  "parallel_group", "cross_over", "comparator_medicinal_product",
  "comparator_placebo", "comparator_other", "therapeutic_area", "sponsor_status",
  "intervention_types_all", "intervention_type_primary", "endpoint",
  "analysis_population", "analysis_type",
  "analysis_specification", "test_method", "estimand", "trunc", "side",
  "measure_class", "scale", "z_operator", "z_source"
)

dictionary_summary <- function(variable, data) {
  if (variable == "n_effect_rows_per_study") {
    study_rows <- unique(data[, c("trial_id", variable)])
    return(compact_numeric(study_rows[[variable]]))
  }
  x <- data[[variable]]
  if (variable == "level") return(compact_categories(x, top_n = 8L))
  if (variable %in% category_vars) return(compact_categories(x))
  if (variable %in% c("enrollment", "n", "n_t", "n_c", "year", "intervention_type_n")) {
    return(compact_numeric(x))
  }
  ""
}

introduction <- paste(
  "Each row represents a reported statistical analysis of a primary endpoint.",
  "Summaries use analysis rows from `euctr.rds`.",
  "The distribution of `n_effect_rows_per_study` uses one row per trial."
)
write_dataset_dictionary(dictionary, public, introduction, dictionary_summary,
                         "doc/datasets/EUCTR_dictionary.md")
