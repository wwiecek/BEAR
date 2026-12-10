# Refresh tracked summaries from saved datasets without rerunning processing.
source("R/write_summary.R")
source("workflow/bear_data_files.R")

for (file in bear_data_files()) {
  message("Summarising ", basename(file))
  data <- readRDS(file)
  if (basename(file) == "psymetadata.rds")
    data <- data[!data$subset %in% "manylabs2018", ]
  write_summary(data, file.path("data_summary", paste0(
    tools::file_path_sans_ext(basename(file)), ".md")))
}
write_summary(readRDS("BEAR.rds"), "data_summary/BEAR.md")
