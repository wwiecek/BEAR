# Build BEAR from processed inputs in data/, then fit and summarise mixtures.
# See process/ for dataset preparation and replications/ for the archive.
# To prepare data/Jerke.rds, see process/Jerke/README.md.
# See process/MetaLab/README.md for the pinned MetaLab input.

source("workflow/build_bear.R")
source("workflow/fit_mixtures.R")
source("workflow/calculate_psr.R")
source("workflow/write_outputs.R")  # Website and presentation outputs
