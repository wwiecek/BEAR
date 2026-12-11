# Map the MetaLab 2026.1 release to BEAR and retain the complete effect-size file.
library(dplyr)
library(readr)
library(stringr)
source("R/write_summary.R")

raw <- new.env(parent = emptyenv())
load("data_raw/Metalab/metalab-2026.1.Rdata", envir = raw)
effects <- raw$metalab_data
registry <- raw$dataset_info

stopifnot(
  identical(raw$metalab_release, "2026.1"),
  nrow(effects) == 2967L, nrow(registry) == 32L,
  !anyDuplicated(registry$short_name),
  setequal(effects$short_name, registry$short_name),
  n_distinct(effects$short_name, effects$study_ID) == 747L,
  n_distinct(effects$short_name, effects$unique_row) == nrow(effects),
  all(!is.na(effects$study_ID) & effects$study_ID != ""),
  all(is.finite(effects$g_calc)),
  all(is.finite(effects$g_var_calc) & effects$g_var_calc > 0)
)

# Publication aliases are based on comparison of citations in the release.
id_overrides <- read_csv("process/MetaLab/study_id_overrides.csv",
                         col_types = cols(.default = col_character()))
meta_overrides <- read_csv("process/MetaLab/meta_doi_overrides.csv",
                           col_types = cols(.default = col_character()))
stopifnot(
  nrow(anti_join(id_overrides, effects,
                by = c("metaid" = "short_name", "study_ID"))) == 0L,
  all(meta_overrides$metaid %in% registry$short_name)
)

# The mapping retains only source DOI candidates matched to a registered title.
study_dois <- read_csv("process/MetaLab/study_dois.csv",
                       col_types = cols(.default = col_character()))
stopifnot(!anyDuplicated(study_dois$doi_study))

meta_info <- registry %>%
  transmute(metaid = short_name, doi_meta_source = na_if(str_to_lower(doi), ""),
            meta_citation = na_if(full_citation, ""),
            sheet_status, data_as_of) %>%
  left_join(select(meta_overrides, metaid, doi_meta), by = "metaid",
            relationship = "one-to-one") %>%
  mutate(doi_meta = if_else(metaid %in% meta_overrides$metaid, doi_meta,
                            doi_meta_source))

# Keep source fields verbatim, renaming fields that clash with BEAR's schema.
metalab <- effects %>%
  rename(metalab_dataset = dataset, metalab_method = method,
         metalab_year = year) %>%
  mutate(metaid = short_name) %>%
  left_join(meta_info, by = "metaid", relationship = "many-to-one") %>%
  left_join(select(id_overrides, metaid, study_ID, studyid),
            by = c("metaid", "study_ID"), relationship = "many-to-one") %>%
  mutate(
    estimate_id = paste(metaid, unique_row, sep = ":"),
    studyid = coalesce(studyid, if_else(str_detect(study_ID, "^\\d+$"),
                                        paste(metaid, study_ID, sep = ":"),
                                        study_ID)),
    b = g_calc, se = sqrt(g_var_calc), z = b / se, z_operator = "=",
    measure = "smd", effect_scale = "smd",
    topic = recode(domain, early_language = "early language acquisition",
                   cognitive_development = "cognitive development"),
    # The citation supplies a year for publications with numeric source IDs.
    year = as.integer(coalesce(
      str_extract(short_cite, "(?<=\\()[12][0-9]{3}(?=[a-z]?\\))"),
      str_extract(metalab_year, "^[12][0-9]{3}$")
    )),
    # For paired or one-sample contrasts, count the same participants once.
    valid_n1 = is.finite(n_1) & n_1 > 0 & n_1 == trunc(n_1),
    valid_n2 = is.finite(n_2) & n_2 > 0 & n_2 == trunc(n_2),
    ss = case_when(
      participant_design == "between" & valid_n1 & valid_n2 ~ n_1 + n_2,
      participant_design %in% c("within_one", "within_two") & valid_n1 ~ n_1
    ),
    # The upstream code tries to recover the paired correlation from the
    # reported means, SDs and paired t before falling back to its imputation.
    recovered_corr = (SD_1^2 + SD_2^2 - n_1 * (x_1 - x_2)^2 / t^2) /
      (2 * SD_1 * SD_2),
    used_imputed_corr = participant_design == "within_two" &
      es_method %in% c("group_means_two", "subj_diff_two", "t_two", "f_two") &
      is.na(corr) & !between(coalesce(recovered_corr, -Inf), .01, .99) &
      !is.na(corr_imputed)
  )

stopifnot(all(study_dois$studyid %in% metalab$studyid))
metalab <- metalab %>%
  left_join(select(study_dois, studyid, doi_study), by = "studyid",
            relationship = "many-to-one") %>%
  select(estimate_id, metaid, studyid, doi_meta, doi_study, topic,
         measure, effect_scale, b, se, z, z_operator, year, ss,
         all_of(names(effects) |>
                  recode(dataset = "metalab_dataset", method = "metalab_method",
                         year = "metalab_year")),
         meta_citation, doi_meta_source, sheet_status, data_as_of,
         used_imputed_corr)

stopifnot(
  nrow(metalab) == nrow(effects), !anyDuplicated(metalab$estimate_id),
  all(is.finite(metalab$z)),
  identical(metalab$b, effects$g_calc),
  identical(metalab$se, sqrt(effects$g_var_calc)),
  identical(metalab$z, effects$g_calc / sqrt(effects$g_var_calc)),
  sum(is.na(metalab$ss)) == 10L,
  n_distinct(metalab$studyid) == 702L,
  sum(metalab$used_imputed_corr) == 494L
)
save_rds_summary(metalab, "data/MetaLab.rds")
