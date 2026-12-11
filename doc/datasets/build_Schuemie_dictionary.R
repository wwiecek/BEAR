# Build the Schuemie dictionary from its definitions and local standalone file.
library(readr)
source("R/dataset_dictionary.R")

dictionary <- read_csv("doc/datasets/Schuemie_dictionary.csv",
                       show_col_types = FALSE)
standalone <- readRDS("data/Schuemie.rds")
stopifnot(identical(dictionary$type, unname(vapply(standalone, typeof, ""))))

dictionary_summary <- function(variable, data) {
  x <- data[[variable]]
  if (variable %in% c("method", "measure", "effect_scale", "z_source",
                      "z_operator")) {
    return(compact_categories(x))
  }
  if (is.logical(x)) return(logical_summary(x))
  if (variable == "year") return(compact_numeric(x))
  ""
}

introduction <- paste(
  "Each row is one ratio estimate extracted from the abstract of a PubMed",
  "article. Summaries use estimates in `Schuemie.rds`."
)
write_dataset_dictionary(dictionary, standalone, introduction,
                         dictionary_summary, "doc/datasets/Schuemie_dictionary.md")
