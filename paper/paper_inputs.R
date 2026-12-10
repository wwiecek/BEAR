# Read saved mixture fits and summaries from both BEAR collections.

read_paper_psr <- function() {
  archive <- readr::read_csv("replications/power_sign_rep.csv",
                            show_col_types = FALSE)
  main <- readr::read_csv("results/power_sign_rep.csv", show_col_types = FALSE)
  dplyr::bind_rows(dplyr::filter(main, !dataset %in% archive$dataset), archive) |>
    dplyr::arrange(dataset)
}

load_paper_mixtures <- function(exclude = NULL) {
  archive <- load_all_mixtures(exclude, mixture_dir = "replications/mixtures")
  fits <- c(load_all_mixtures(c(exclude, names(archive))), archive)
  fits[sort(names(fits))]
}
