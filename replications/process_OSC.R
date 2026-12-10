# Prepare the Reproducibility Project: Psychology source table.
# Source package: https://osf.io/ytpuq/overview

source("R/write_summary.R")
osc_raw <- read.csv("data_raw/OSC/reproducibility_package/rpp_data.csv",
                    header = TRUE, fileEncoding = "latin1")
char_cols <- vapply(osc_raw, is.character, logical(1))
osc_raw[char_cols] <- lapply(osc_raw[char_cols], iconv, from = "latin1",
                             to = "UTF-8", sub = "")
osc_raw$doi_replication <- "10.1126/science.aac4716"
# dt_osc <-  osc_raw %>% 
#   transmute(p_orig = T_pval_USE..O., 
#             p_repl = T_pval_USE..R.) %>% 
#   mutate(z_orig = qnorm(1 - p_orig/2),
#          z_repl = qnorm(1 - p_repl/2))
saveRDS(osc_raw, "replications/data/OSC.rds")
write_summary(osc_raw, "replications/data_summary/OSC.md")
