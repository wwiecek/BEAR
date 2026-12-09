# Calculate performance summaries for the datasets in the main BEAR release.
library(tidyverse)
source("R/helpers.R")
source("R/mix.R")
source("R/psr.R")
source("R/psr_summary.R")

bear <- readRDS("BEAR.rds")
bear_summary_psr <- bear %>% 
  mutate(dataset = ifelse(dataset == "clinicaltrials" | dataset == "euctr", "ctgov_euctr", dataset)) %>% 
  group_by(dataset) %>% 
  mutate(z_operator = ifelse(is.na(z_operator), "=", z_operator)) %>% 
  # if we used 1.96 here, we'd lose a big chunk of scraping studies that reported p of 0.05
  summarise(prop_signif = sum((abs(z) > 1.959) & (z_operator != "<"))/n())

write_csv(summarise_mixture_psr(load_all_mixtures(), bear_summary_psr),
          "results/power_sign_rep.csv")
