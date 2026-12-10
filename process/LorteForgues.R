# Build the Lortie-Forgues and Inglis (2019) education RCT dataset.
# Download LFI_ES.xlsx (CC BY 4.0) from doi:10.6084/m9.figshare.7796714.v1
# (file 14510777) into data_raw/LortieForgues/.
library(dplyr)
library(readr)
library(readxl)
source("R/write_summary.R")

workbook <- "data_raw/LortieForgues/LFI_ES.xlsx"
# The reviewed crosswalk refers to data rows in this workbook version.
stopifnot(unname(tools::md5sum(workbook)) ==
            "3195e6bfb0bd4deb397fecee918857c3")
effects <- read_excel(workbook) %>%
  mutate(workbook_row = row_number())
crosswalk <- read_csv("process/LorteForgues_crosswalk.csv",
                      col_types = "icccciii")
stopifnot(nrow(effects) == 271L, !anyDuplicated(crosswalk$workbook_row),
          setequal(crosswalk$workbook_row, effects$workbook_row))

lortie <- effects %>%
  left_join(crosswalk, by = "workbook_row", relationship = "one-to-one") %>%
  group_by(studyid) %>%
  mutate(trial_n = if (n_distinct(reported_n) == 1L) {
    first(reported_n)
  } else {
    NA_integer_
  }) %>%
  ungroup() %>%
  transmute(
    dataset = "LorteForgues", estimate_id = sprintf("LFI-%03d", workbook_row),
    studyid, intervention, report_id, outcome_label, supplement_page,
    year = Year, topic = Topic, subset = Funder, school_level = Level,
    trial_type = Type, method = "rct", measure = "smd", effect_scale = "smd",
    b = ES, se = SED, z = b / se, z_operator = "=", p = 2 * pnorm(-abs(z)),
    p_source = pvalue, significant_source = as.logical(Sig),
    ci_low_source = CI_Low, ci_up_source = CI_Up, ss, trial_n, reported_n,
    author_selected = RandomRank %in% 1, largest_effect = MaxRank %in% 1,
    outcome_rank = as.integer(OutcomeRank)
  )
trials <- lortie %>%
  summarise(
    n_selected = sum(author_selected), n_largest = sum(largest_effect),
    ranks_valid = setequal(outcome_rank, seq_len(n())),
    .by = c(studyid, subset)
  )
stopifnot(
  !anyNA(lortie$studyid), all(startsWith(lortie$studyid, lortie$subset)),
  nrow(trials) == 141L, all(trials$n_selected == 1L),
  all(trials$n_largest == 1L), all(trials$ranks_valid),
  all(table(trials$subset)[c("EEF", "NCEE")] == c(82L, 59L)),
  all(table(lortie$subset)[c("EEF", "NCEE")] == c(140L, 131L)),
  !anyDuplicated(lortie$estimate_id), all(lortie$se > 0),
  all(is.finite(lortie$z))
)
save_rds_summary(lortie, "data/LorteForgues.rds")
