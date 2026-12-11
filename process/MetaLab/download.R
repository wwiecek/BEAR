# Download the public R export and field specifications for MetaLab 2026.1.
# The source commit pins the same release served by the MetaLab site's R API.
release <- "2026.1"
commit <- "52626ac65c93436afe6a774615a24735e4c860d1"
base_url <- paste0("https://raw.githubusercontent.com/langcog/metalab/",
                   commit, "/")
files <- c("resources/metalab.Rdata", "slices/spec.json",
           "slices/spec_derived.json", "slices/datasets.json", "slices/stats.json")
targets <- c(paste0("metalab-", release, ".Rdata"), basename(files[-1]))
checksums <- c("4434b7010b2f9116cdc663aa53bae507",
               "21b9458ec28266d96d3bdf49d4a4e456",
               "8cff2798f817d3086c0f53234b262a4c",
               "202c45ddd17bb14b9afb3828eb91a2a1",
               "696dbed5c567ac71f27aff2bce60253f")
dir.create("data_raw/Metalab", recursive = TRUE, showWarnings = FALSE)
for (i in seq_along(files)) {
  target <- file.path("data_raw/Metalab", targets[i])
  if (file.exists(target) && tools::md5sum(target)[[1]] == checksums[i]) next
  download <- tempfile(tmpdir = dirname(target))
  status <- download.file(paste0(base_url, files[i]), download, mode = "wb")
  stopifnot(status == 0L, tools::md5sum(download)[[1]] == checksums[i],
            file.rename(download, target))
}
