# Build the MetaLab dictionary from its definitions and local standalone file.
library(readr)
source("R/dataset_dictionary.R")

dictionary <- read_csv("doc/datasets/MetaLab_dictionary.csv",
                       show_col_types = FALSE)
standalone <- readRDS("data/MetaLab.rds")
stopifnot(identical(dictionary$type,
                    unname(vapply(standalone[dictionary$variable], typeof, ""))))

dictionary_summary <- function(variable, data) {
  x <- data[[variable]]
  if (variable %in% c("topic", "participant_design", "peer_reviewed",
                      "es_method", "sheet_status")) return(compact_categories(x))
  if (variable == "used_imputed_corr") return(logical_summary(x))
  if (variable %in% c("year", "ss", "n_1", "n_2", "mean_age_months")) {
    return(compact_numeric(x))
  }
  ""
}

introduction <- paste(
  "Each row is one effect-size estimate.",
  "Summaries use all estimates in `MetaLab.rds`.",
  "MetaLab age fields are in days unless marked as months."
)
write_dataset_dictionary(dictionary, standalone, introduction,
                         dictionary_summary, "doc/datasets/MetaLab_dictionary.md")
