# Run after process/Lang.R to check the saved Lang data against the source.

library(dplyr)
library(haven)

raw <- read_dta("data_raw/Lang/23259data/Data/cr_append.dta", encoding = "latin1")
lang <- readRDS("data/Lang.rds")
main_sample <- abs(lang$z) >= 1.96 & abs(lang$z) < 10
main <- lang[main_sample, ]

paper_id <- paste0("Lang_paper_", raw$unique_paperid)
studyid <- case_when(
  raw$unique_paperid %in% 2:5 ~ "Lang_paper_2",
  raw$unique_paperid %in% 29:31 ~ "Lang_paper_29",
  raw$unique_paperid %in% 42:43 ~ "Lang_paper_42",
  TRUE ~ paper_id
)
stopifnot(
  nrow(lang) == 3885L, nrow(raw) == nrow(lang),
  identical(lang$studyid, studyid),
  identical(lang$source_mht, raw$MHT),
  identical(lang$z, raw$t),
  identical(lang$b, raw$coef_dr),
  identical(lang$se, raw$se_dr),
  identical(lang$source_coef, raw$coef),
  identical(lang$source_se2, raw$se2),
  identical(lang$source_se3, raw$se3),
  identical(lang$source_p_value2, raw$p_value2),
  identical(lang$source_t_stat, raw$t_stat),
  n_distinct(paper_id) == 736L, n_distinct(lang$studyid) == 730L,
  nrow(main) == 2082L,
  n_distinct(paper_id[main_sample]) == 663L,
  n_distinct(main$studyid) == 660L,
  identical(vapply(c(.04, .03, .02, .01),
                   function(p) sum(main$p < p), integer(1)),
            c(1963L, 1815L, 1631L, 1384L))
)

# Consolidating paper IDs must not collapse distinct multiple-testing groups.
grouped <- !is.na(raw$MHT)
stopifnot(n_distinct(paper_id[grouped], raw$MHT[grouped]) ==
            n_distinct(studyid[grouped], lang$source_mht[grouped]))

# These source rows belong to Jessoe, despite the titles in the Stata file.
jessoe <- filter(lang, studyid == "Lang_paper_474")
stopifnot(
  all(lang$studyid[c(2052L, 2054L)] == "Lang_paper_474"),
  nrow(jessoe) == 14L, n_distinct(jessoe$source_title) == 1L,
  sum(lang$studyid == "Lang_paper_472") == 6L
)
cat("Lang checks passed: 3,885 tests from 730 articles.\n")
