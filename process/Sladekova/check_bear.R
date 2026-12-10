# Check Fisher-only inclusion after rebuilding BEAR.rds.
library(dplyr)

sladekova <- readRDS("data/Sladekova.rds")
bear <- readRDS("BEAR.rds") %>% filter(dataset == "Sladekova")
fisher <- sladekova %>% filter(effect_scale == "fisher_z")
stopifnot(nrow(bear) == 2758, all(bear$effect_scale == "fisher_z"))
for (column in c("metaid", "studyid", "doi_meta", "topic", "measure",
                 "b", "se", "z", "ss"))
  stopifnot(identical(bear[[column]], fisher[[column]]))

message("Sladekova BEAR inclusion check passed: ", nrow(bear), " rows.")
