# Build the ClinicalTrials.gov data dictionary markdown from the saved public
# analytic file and the hand-maintained dictionary CSV.

library(readr)
source("R/dataset_dictionary.R")

dictionary_file <- "doc/datasets/clinicaltrials_gov_dictionary.csv"
data_file <- "data/clinicaltrialsgov.rds"
out_file <- "doc/datasets/clinicaltrials_gov_dictionary.md"

dictionary_summary <- function(variable, data) {
  if (!variable %in% names(data)) return("")
  if (variable %in% c("n_effect_rows_per_study", "n_outcomes_per_study")) {
    study_rows <- unique(data[, c("nct_id", variable)])
    return(compact_numeric(study_rows[[variable]]))
  }
  x <- data[[variable]]

  category_vars <- c(
    "effect_source", "study_type", "phase", "overall_status", "allocation",
    "intervention_model", "primary_purpose", "masking", "domain_primary",
    "intervention_type_primary", "lead_sponsor_class", "outcome_type",
    "measure_class", "scale", "z_operator"
  )
  numeric_vars <- c(
    "year", "enrollment", "number_of_arms", "number_of_groups",
    "n_design_groups", "n_effect_rows_per_study", "n_outcomes_per_study"
  )
  logical_vars <- c(
    "direction_unknown", "has_posted_results", "is_factorial", "is_crossover",
    "has_placebo_comparator", "domain_oncology", "is_drug_trial",
    "is_biological_trial", "is_device_trial", "is_procedure_trial",
    "is_behavioral_trial", "is_vaccine_trial",
    "is_cell_or_gene_therapy_trial", "is_diagnostic_trial",
    "has_industry_sponsor", "is_multi_arm", "has_baseline_measurements",
    "raw_multi_arm_trial", "include_in_bear"
  )

  if (variable %in% category_vars) return(compact_categories(x))
  if (variable %in% numeric_vars) return(compact_numeric(x))
  if (variable %in% logical_vars) return(logical_summary(x))
  ""
}

dictionary <- read_csv(dictionary_file, show_col_types = FALSE)
public <- readRDS(data_file)

introduction <- paste0(
  "The summary column is computed from `clinicaltrialsgov.rds` when ",
  "this dictionary is regenerated. Counts are row-level effect ",
  "counts, not unique trial counts."
)
write_dataset_dictionary(dictionary, public, introduction, dictionary_summary,
                         out_file)
