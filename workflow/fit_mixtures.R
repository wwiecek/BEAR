# Fit the mixtures for the datasets in the main BEAR release.
library(tidyverse)
library(tictoc)
library(digest)
source("R/helpers.R")
source("R/mix.R")
source("R/fit_mixture_set.R")
set.seed(1990)

bear_list <-
  readRDS("BEAR.rds") %>%
  mutate(z_operator = ifelse(is.na(z_operator), "=", z_operator)) %>%
  # Choice of subsets, merging of datasets etc. for BEAR modelling paper
  # for now only...
  # (1) We merge EUDRA CT and clinicaltrials.gov into a single database of trials
  mutate(dataset = ifelse(dataset == "clinicaltrials" | dataset == "euctr",  "ctgov_euctr", dataset)) %>%
  # Divide into the relevant datasets (which may be processed further individually)
  split(., .$dataset) %>% 
  lapply(calc_study_weights)

bear_list_thin <- lapply(bear_list, thin_df)
fit_mixture_set(bear_list_thin, "mixtures", "results/mixtures_hash.rds")
save(bear_list_thin, file = "paper/bear_lists.Rdata")
