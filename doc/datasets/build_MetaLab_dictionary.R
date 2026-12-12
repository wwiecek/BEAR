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
                      "native_lang", "infant_type", "group_name_1", "group_name_2",
                      "response_mode", "dependent_measure", "es_method",
                      "measure", "effect_scale", "z_operator")) {
    return(compact_categories(x))
  }
  if (variable == "imputed_corr") {
    used <- sum(!is.na(x))
    return(paste0("Used in ", format_n(used), " (", format_pct(used / length(x)),
                  ")"))
  }
  if (variable %in% c("year", "ss", "n_1", "n_2", "mean_age_months")) {
    return(compact_numeric(x))
  }
  ""
}

introduction <- paste(
  "Each row is one effect-size estimate.",
  "Summaries use all estimates in `MetaLab.rds`.",
  "Mean participant age is given in months."
)
write_dataset_dictionary(dictionary, standalone, introduction,
                         dictionary_summary, "doc/datasets/MetaLab_dictionary.md")
