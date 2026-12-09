# Read both collections for the optimism paper.
source("replications/mixture_inputs.R")

read_paper_data <- function() {
  bear <- readRDS("BEAR.rds")
  archive <- readRDS("replications/BEAR_replications.rds")
  dplyr::bind_rows(dplyr::filter(bear, !dataset %in% archive$dataset), archive)
}

read_paper_psr <- function() {
  dplyr::bind_rows(
    readr::read_csv("results/power_sign_rep.csv", show_col_types = FALSE),
    readr::read_csv("replications/power_sign_rep.csv", show_col_types = FALSE)
  ) |>
    dplyr::arrange(dataset)
}

load_paper_mixtures <- function(exclude = NULL) {
  archive <- load_all_mixtures(exclude, mixture_dir = "replications/mixtures")
  fits <- c(load_all_mixtures(c(exclude, names(archive))), archive)
  fits[sort(names(fits))]
}

load_paper_mixture_inputs <- function(exclude = NULL, envir = parent.frame()) {
  bear_env <- new.env(parent = emptyenv())
  load("paper/bear_lists.Rdata", envir = bear_env)
  archive <- replication_mixture_inputs()
  main_names <- setdiff(names(bear_env$bear_list_thin), names(archive))
  inputs <- c(bear_env$bear_list_thin[main_names], archive)
  inputs <- inputs[!names(inputs) %in% exclude]

  psr_table <- read_paper_psr() %>%
    dplyr::filter(!dataset %in% exclude) %>%
    dplyr::transmute(dataset,
                     group = bear_dataset_classes$workflow_classification[dataset],
                     PoS = assurance) %>%
    dplyr::arrange(dplyr::desc(PoS))

  assign("mixtures", load_paper_mixtures(exclude), envir = envir)
  assign("bear_list_thin", inputs, envir = envir)
  assign("psr_table", psr_table, envir = envir)
  invisible(NULL)
}
