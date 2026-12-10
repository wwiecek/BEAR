# Fit and summarise the original and replication distributions.
library(tidyverse)
library(tictoc)
library(digest)
source("R/helpers.R")
source("R/mix.R")
source("R/psr.R")
source("R/fit_mixture_set.R")
source("R/psr_summary.R")
source("replications/mixture_inputs.R")

replication_inputs <- replication_mixture_inputs()
fit_mixture_set(replication_inputs, "replications/mixtures",
                "replications/mixtures_hash.rds")

observed <- imap_dfr(replication_inputs, function(data, dataset) {
  summarise(data, dataset = .env$dataset,
            prop_signif = mean(abs(z) > 1.959 & z_operator != "<"))
})
write_csv(summarise_mixture_psr(
  load_all_mixtures(mixture_dir = "replications/mixtures"), observed
), "replications/power_sign_rep.csv")
