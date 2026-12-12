# Build the Jerke dictionary from its definitions and local standalone file.
library(readr)
source("R/dataset_dictionary.R")

dictionary <- read_csv("doc/datasets/Jerke_dictionary.csv", show_col_types = FALSE)
jerke <- readRDS("data/Jerke.rds")
stopifnot(identical(dictionary$type, unname(vapply(jerke, typeof, ""))))

dictionary_summary <- function(variable, data) {
  if (variable == "test_sides") return(compact_categories(data[[variable]]))
  if (variable %in% c("year", "ss", "df")) {
    return(compact_numeric(data[[variable]]))
  }
  ""
}

write_dataset_dictionary(
  dictionary, jerke, "Each row is one extracted test. Summaries count tests.",
  dictionary_summary, "doc/datasets/Jerke_dictionary.md"
)
