# Check the prepared inputs and combined BEAR dataset without writing outputs.

downloads <- read.csv("site/dataset_downloads.csv")
missing_downloads <- downloads$file_name[
  !file.exists(file.path("data", downloads$file_name))]
if (length(missing_downloads)) {
  stop("Missing dataset downloads in data/: ",
       paste(missing_downloads, collapse = ", "), call. = FALSE)
}

Sys.setenv(BEAR_CHECK_ONLY = "true")
source("workflow/build_bear.R")
print(table(bear$dataset))
