# Prepare the test statistics released by Jerke et al. (2025).
# Acquisition, source validation and release notes are in process/Jerke/README.md.
library(dplyr)
library(readr)
library(stringr)
library(tidyr)
source("R/write_summary.R")

master <- read_csv(
  "data_raw/Jerke/master.csv",
  col_types = cols(
    .default = col_skip(), year = col_integer(), title = col_character(),
    author1 = col_character(), author2 = col_character(),
    author3 = col_character(), author4 = col_character(),
    author5 = col_character(), author6 = col_character(),
    author7 = col_character(), author8 = col_character(),
    n = col_double(), df = col_double(), pval = col_double(),
    tail = col_integer(), z_rekursiv_regular = col_double()
  )
)
stop_for_problems(master)

# Rows without a tail code are bibliographic records without test results.
tests <- master %>% filter(!is.na(tail))
stopifnot(nrow(master) == 16044, nrow(tests) == 13736,
          all(is.na(master$pval[is.na(master$tail)])),
          !anyNA(tests[c("title", "author1", "year", "pval")]),
          n_distinct(tests$title, tests$year) == 600,
          n_distinct(tests$title, tests$year, tests$author1) == 600,
          all(tests$tail %in% 1:2), all(between(tests$pval, 0, 1)),
          all(tests$n > 0 & tests$n == floor(tests$n), na.rm = TRUE),
          all(tests$df > 0 & tests$df == floor(tests$df), na.rm = TRUE))

# The released z-values are unsigned. Zero p-values have no archived z and
# no information on the original precision with which to recover one.
jerke <- tests %>%
  unite(authors, starts_with("author"), sep = "; ", na.rm = TRUE) %>%
  transmute(
    studyid = str_c(title, " (", year, ")"),
    title,
    authors,
    year,
    ss = n,
    df,
    test_sides = tail,
    p = pval,
    z = z_rekursiv_regular,
    z_operator = if_else(!is.na(z), "=", NA_character_)
  )

# Validate the published selection against the raw archive. The Stata code's
# cutoff of 7 recovers both headline counts. The paper states a cutoff of 10.
two_sided <- jerke %>% filter(test_sides == 2L)
usable <- two_sided %>% filter(!is.na(z))
paper_counts <- usable %>% filter(z < 7)
nonzero_p <- jerke %>% filter(p > 0)
stopifnot(
  nrow(two_sided) == 13451, n_distinct(two_sided$studyid) == 580,
  sum(!is.na(jerke$z)) == 13555,
  identical(is.na(jerke$z), jerke$p == 0),
  all(is.finite(nonzero_p$z) & nonzero_p$z >= 0),
  max(abs(nonzero_p$z -
            qnorm(nonzero_p$p / nonzero_p$test_sides, lower.tail = FALSE))) < 1e-9,
  nrow(usable) == 13270, n_distinct(usable$studyid) == 577,
  sum(usable$z < 10) == 12805,
  nrow(paper_counts) == 12340, n_distinct(paper_counts$studyid) == 571,
  round(100 * mean(two_sided$p < .05)) == 56
)

save_rds_summary(jerke, "data/Jerke.rds")
