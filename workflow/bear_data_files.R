# Processed inputs for release summaries, including older submodule checkouts.
bear_data_files <- function(data_dir = "data") {
  files <- list.files(data_dir, pattern = "\\.rds$", full.names = TRUE)
  files[!basename(files) %in% c("ManyLabs2.rds", "OSC.rds", "SCORE_replications.rds")]
}
