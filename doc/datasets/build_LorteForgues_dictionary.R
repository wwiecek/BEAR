# Build the Lortie-Forgues and Inglis dictionary from the standalone file.
library(readr)
source("R/dataset_dictionary.R")

dictionary <- read_csv("doc/datasets/LorteForgues_dictionary.csv",
                       show_col_types = FALSE)
public <- readRDS("data/LorteForgues.rds")
stopifnot(identical(dictionary$type, unname(vapply(public, typeof, ""))))

dictionary_summary <- function(variable, data) {
  x <- data[[variable]]
  if (is.logical(x)) return(logical_summary(x))
  if (variable %in% c("subset", "school_level", "trial_type", "topic")) {
    return(compact_categories(x))
  }
  if (variable %in% c("ss", "trial_n", "reported_n", "year", "outcome_rank")) {
    return(compact_numeric(x))
  }
  ""
}

write_dataset_dictionary(
  dictionary, public,
  paste("Each row represents one primary academic outcome estimate.",
        "Summaries use estimates in `LorteForgues.rds`."),
  dictionary_summary, "doc/datasets/LorteForgues_dictionary.md"
)
