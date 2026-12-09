# Check psymetadata and Nuijten after rebuilding BEAR.rds.
library(dplyr)

b <- readRDS("BEAR.rds")
psy <- filter(b, dataset == "psymetadata")
nuijten <- filter(b, dataset == "Nuijten")
stopifnot(nrow(psy) == 8514, nrow(nuijten) == 2439,
          sum(psy$effect_scale == "raw") == 1630,
          sum(psy$effect_scale == "fisher_z") == 1083,
          sum(psy$effect_scale == "smd") == 5801,
          all(nuijten$measure == "correlation"),
          all(nuijten$effect_scale == "fisher_z"))
message("psymetadata and Nuijten BEAR inclusion checks passed.")
