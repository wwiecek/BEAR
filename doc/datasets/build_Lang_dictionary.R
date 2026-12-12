# Build the Lang dictionary from the definitions and standalone dataset.
library(readr)
source("R/dataset_dictionary.R")

dictionary <- read_csv("doc/datasets/Lang_dictionary.csv", show_col_types = FALSE)
standalone <- readRDS("data/Lang.rds")
stopifnot(identical(dictionary$type,
                    unname(vapply(standalone[dictionary$variable], typeof, ""))))

dictionary_summary <- function(variable, data) {
  x <- data[[variable]]
  if (variable %in% c("method", "method_merged", "lang_source", "source_report")) {
    return(compact_categories(x))
  }
  if (variable == "year") return(compact_numeric(x))
  ""
}

introduction <- paste(
  "Each row is one hypothesis test extracted from an economics article.",
  "Summaries count tests in `Lang.rds`."
)
write_dataset_dictionary(dictionary, standalone, introduction,
                         dictionary_summary, "doc/datasets/Lang_dictionary.md")
