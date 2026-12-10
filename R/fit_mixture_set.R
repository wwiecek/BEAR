# Fit mixtures whose inputs or settings have changed, and update the cache.
fit_mixture_set <- function(datasets, mixture_dir, hash_path, n_runs = 5) {
  dir.create(mixture_dir, showWarnings = FALSE, recursive = TRUE)
  mixture_input_cols <- c("z", "z_operator", "weights")
  # Changes to the fitting code or number of starts also require new fits.
  mixture_code_hash <- digest("R/mix.R", file = TRUE)
  bear_hash <- lapply(datasets, function(df) {
    digest(list(df[mixture_input_cols], mixture_code_hash, n_runs))
  })

  previous_hash <- if(file.exists(hash_path)) {
    readRDS(hash_path)
  } else {
    list()
  }

  # Find out what changed
  changed <- names(bear_hash)[
    !(names(bear_hash) %in% names(previous_hash)) |
      vapply(names(bear_hash), function(nm) {
        !identical(bear_hash[[nm]], previous_hash[[nm]])
      }, logical(1))
  ]
  missing_fit <- names(bear_hash)[
    !file.exists(file.path(mixture_dir, paste0(names(bear_hash), ".rds")))
  ]
  mtofit <- union(changed, missing_fit)

  # Unconstrained optimisation should usually be faster than the old constrained
  # Nelder-Mead path, but some larger datasets can still take a few minutes.
  for(nm in mtofit) {
    fnm <- file.path(mixture_dir, paste0(nm, ".rds"))
    message(nm)
    tic()
    df <- datasets[[nm]]
    # Keep starts reproducible even when only a subset of datasets needs refitting.
    set.seed(1990)
    cfit <- fit_mixture(
      z = df$z, operator = df$z_operator, weights = df$weights,
      mode = "unconstr", n_runs = n_runs
    )
    saveRDS(cfit, fnm)
    toc()
    print(cfit)
  }
  saveRDS(bear_hash, hash_path)
  invisible(bear_hash)
}
