# Extract reported analyses of primary EUCTR endpoints from the SQLite snapshot.
# Set EUCTR_OUTPUT to build a candidate without replacing data/euctr.rds.

library(dplyr)
library(lubridate)
library(stringr)
source("R/write_summary.R")
source("R/z_derivation_helpers.R")
source("process/euctr/validate_euctr.R")

snapshot <- Sys.getenv("EUCTR_SNAPSHOT",
                       "data_raw/eutrials/data/euctr_trials.sqlite")
out_path <- Sys.getenv("EUCTR_OUTPUT", "data/euctr.rds")
audit_dir <- "data_raw/eutrials/derived/primary_analyses"
dir.create(audit_dir, recursive = TRUE, showWarnings = FALSE)

# Read SQLite JSONB without flattening fields across endpoints or analyses.
extracted <- tempfile(fileext = ".jsonl")
status <- system2("python3", shQuote(c("process/euctr/euctr_extract.py",
                                     snapshot, extracted)))
if (status != 0L) {
  unlink(extracted)
  stop("Could not extract the EUCTR snapshot with Python and SQLite JSONB support.")
}
records <- lapply(readLines(extracted, encoding = "UTF-8", warn = FALSE),
                  jsonlite::fromJSON, simplifyVector = FALSE)
unlink(extracted)

# JSON nulls represent missing fields, including fields absent across the snapshot.
missing_fields <- function(row) {
  row[vapply(row, is.null, logical(1))] <- list(NA)
  row
}
metadata <- bind_rows(lapply(records, function(x) {
  missing_fields(x[setdiff(names(x), c("products", "endpoints", "analyses"))])
}))
# Trial results can be shared across country protocols. Review any differences
# in the extracted endpoint or analysis data before counting candidate effects.
copies <- metadata %>%
  mutate(record_order = row_number()) %>%
  group_by(trial_id) %>%
  filter(n() > 1L) %>%
  mutate(results_conflict = {
    results <- lapply(records[record_order], function(x) x[c("endpoints", "analyses")])
    length(unique(results)) > 1L
  }) %>%
  ungroup() %>%
  select(trial_id, id, results_conflict, randomisation_raw, allocation_raw)
write.csv(copies, file.path(audit_dir, "country_copies.csv"), row.names = FALSE)
if (any(copies$results_conflict)) {
  warning("Conflicting country results await review in country_copies.csv.")
}

metadata <- metadata %>%
  mutate(
    randomised_evidence = randomisation_raw %in% "Yes" |
      str_detect(coalesce(allocation_raw, ""), '"ALLOCATION.randControlled"'),
    nonrandomised_evidence = randomisation_raw %in% "No" |
      str_detect(coalesce(allocation_raw, ""), '"ALLOCATION.nonRandControlled"')
  ) %>%
  group_by(trial_id) %>%
  mutate(
    randomisation = case_when(
      any(randomised_evidence) & any(nonrandomised_evidence) ~ "conflicting",
      any(randomised_evidence) ~ "randomised",
      any(nonrandomised_evidence) ~ "non_randomised",
      TRUE ~ "unknown"
    ),
    record_ids = paste(sort(id), collapse = " | ")
  ) %>%
  ungroup() %>%
  anti_join(filter(copies, results_conflict), by = "trial_id") %>%
  arrange(id) %>%
  distinct(trial_id, .keep_all = TRUE) %>%
  mutate(
    # The registry scope establishes interventional study type.
    study_type = "INTERVENTIONAL",
    allocation = case_when(
      randomisation == "randomised" ~ "RANDOMIZED",
      randomisation == "non_randomised" ~ "NON_RANDOMIZED"
    ),
    completion_date = ymd(substr(completion_date, 1, 10), quiet = TRUE),
    date = ymd(substr(date, 1, 10), quiet = TRUE),
    year = year(coalesce(completion_date, date)),
    phase = case_when(
      phase_code == "1" ~ "PHASE1", phase_code == "12" ~ "PHASE1/PHASE2",
      phase_code == "2" ~ "PHASE2", phase_code %in% c("23", "123") ~ "PHASE2/PHASE3",
      phase_code == "3" ~ "PHASE3", str_detect(phase_code, "4") ~ "PHASE4"
    )
  ) %>%
  select(-randomised_evidence, -nonrandomised_evidence, -phase_code)

# Collect the nested rows only from the selected source record for each trial.
records <- records[vapply(records, function(x) x$id, "") %in% metadata$id]
products <- bind_rows(unlist(lapply(records, function(x) {
  lapply(x$products, function(row) {
    missing_fields(c(id = x$id, trial_id = x$trial_id, row))
  })
}), recursive = FALSE))
write.csv(products, file.path(audit_dir, "intervention_products.csv"),
          row.names = FALSE, na = "")

endpoints <- bind_rows(unlist(lapply(records, function(x) {
  lapply(x$endpoints, function(row) missing_fields(c(row, id = x$id)))
}), recursive = FALSE))
analyses <- bind_rows(unlist(lapply(records, function(x) {
  lapply(x$analyses, function(row) missing_fields(c(row, id = x$id)))
}), recursive = FALSE))

# Some reported numbers use a decimal comma or carry an inequality in the value.
number <- function(x) {
  suppressWarnings(as.numeric(str_replace(str_trim(x), ",", ".")))
}
analyses <- analyses %>%
  mutate(
    pval_raw = pval, trunc_raw = trunc,
    embedded_operator = str_extract(str_trim(pval), "^(?:<=|>=|[<>≤≥=])"),
    p_operator_raw = coalesce(na_if(str_trim(trunc), ""), embedded_operator, "="),
    pval = number(str_remove(str_trim(pval), "^(?:<=|>=|[<>≤≥=])")),
    p_input = if_else(
      p_operator_raw %in% c("=", "<", ">", "<=", ">=", "≤", "≥") &
        (is.na(embedded_operator) | embedded_operator == p_operator_raw),
      pval, NA_real_
    ),
    across(c(estimate, lower, upper, level), number),
    estimand = str_remove(estimand, "^PARAMETER_TYPE\\."),
    side = str_remove(side, "^CONF_INTERVAL_SIDE\\."),
    measure_label = case_when(
      estimand %in% c("meanDiffFinal", "meanDiffNet") ~ "Mean Difference",
      estimand %in% c("medianDiffFinal", "medianDiffNet") ~ "Median Difference",
      is.na(estimand) | estimand == "other" ~ coalesce(estimand_other, estimand),
      TRUE ~ estimand
    ),
    analysis_text = norm_trial_text(paste(analysis_title, analysis_description,
                                         analysis_comment, linked_population_text)),
    endpoint_text = norm_trial_text(endpoint_description),
    subgroup = linked_subgroup | str_detect(
      analysis_text, paste0(
        "\\b(?:sub[ -]?group analysis|sub[ -]?group of|",
        "analysis (?:of|in|for) (?:the |a |this )?sub[ -]?group|sub[ -]?group *[:(])"
      )
    ),
    overall = str_detect(
      analysis_text,
      paste0("\\b(?:intent(?:ion)?[ -]to[ -]treat|itt population|full analysis set|",
             "all randomi[sz]ed (?:participants|subjects|patients)|",
             "overall (?:analysis |study )?population)\\b")
    ) | (
      str_detect(endpoint_text,
                 "\\b(?:intent(?:ion)?[ -]to[ -]treat|itt population)\\b") &
        !str_detect(analysis_text,
                    "\\b(?:per[ -]protocol|as[ -]treated|safety population)\\b")
    ),
    analysis_population = case_when(
      subgroup ~ "subgroup", overall ~ "overall", TRUE ~ "unresolved"
    ),
    endpoint_key = coalesce(as.character(endpoint_id),
                            paste0("endpoint-", endpoint_order)),
    analysis_key = coalesce(as.character(analysis_id),
                            paste0("analysis-", analysis_order))
  ) %>%
  select(-embedded_operator, -analysis_text, -endpoint_text, -linked_subgroup,
         -linked_population_text, -subgroup, -overall)

derived <- bind_cols(analyses, with(analyses, derive_trial_z(
  estimate, lower, upper, p_input, p_operator_raw,
  ci_level = level, ci_sides = side, measure_label = measure_label,
  default_ci_level = 95
))) %>%
  left_join(metadata, by = "id", relationship = "many-to-one") %>%
  mutate(
    effect_id = paste(trial_id, endpoint_key, analysis_key, sep = "/"),
    endpoint = "primary",
    # A p-value can support z even when it cannot justify an SE on this scale.
    se = if_else(z_source == "ci", se, NA_real_)
  )

counts <- derived %>%
  summarise(n_usable_analyses = sum(!is.na(z)), .by = c(id, endpoint_order))
endpoint_audit <- endpoints %>%
  left_join(counts, by = c("id", "endpoint_order")) %>%
  mutate(n_usable_analyses = coalesce(n_usable_analyses, 0L))
write.csv(endpoint_audit, file.path(audit_dir, "primary_endpoints.csv"),
          row.names = FALSE)
saveRDS(derived, file.path(audit_dir, "reported_primary_analyses.rds"))

d_clean <- derived %>%
  filter(!is.na(z)) %>%
  add_count(trial_id, name = "n_effect_rows_per_study") %>%
  select(-record_ids, -endpoint_id, -analysis_id, -endpoint_key, -analysis_key,
         -allocation_raw, -trunc_raw, -measure_label, -p_input, -ratio_like,
         -already_log, -percent_rescaled, -log_ok, -ci_level, -ci_sides,
         -p_sides, -z_crit, -p_num, -z_ci, -z_p, -use_ci, -sym_ratio) %>%
  select(-endpoint_order, -analysis_order) %>%
  relocate(trial_id, id, effect_id)

stopifnot(
  nrow(derived) == sum(endpoint_audit$n_reported_analyses),
  nrow(d_clean) == sum(endpoint_audit$n_usable_analyses),
  !anyDuplicated(derived[c("id", "endpoint_order", "analysis_order")]),
  !anyDuplicated(d_clean$effect_id),
  all(d_clean$z_operator %in% c("=", "<", ">"))
)
cat(nrow(metadata), "trials,", nrow(endpoint_audit), "primary endpoints,",
    sum(endpoint_audit$n_usable_analyses == 0), "without usable analyses,",
    nrow(d_clean), "usable analyses\n")
validate_euctr(d_clean, endpoint_audit, derived)

if (out_path == "data/euctr.rds") {
  save_rds_summary(d_clean, out_path)
} else {
  saveRDS(d_clean, out_path)
}
