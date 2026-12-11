# Check Schuemie's derived statistics and find overlap with BEAR medical scrapes.
library(dplyr)
library(readxl)

schuemie <- readRDS("data/Schuemie.rds")
audit_dir <- "data_raw/Schuemie2014/audit"
dir.create(audit_dir, showWarnings = FALSE)

# Preserve workbook rows that need checking against the underlying abstracts.
xlsx <- read_excel("data_raw/Schuemie2014/appendix g revision.xlsx",
                   sheet = "NeatTable", skip = 1, col_types = "text",
                   .name_repair = "minimal")
stopifnot(
  identical(schuemie$studyid, xlsx[["PMID"]]),
  identical(schuemie$ratio, as.numeric(xlsx[["Effect estimate"]])),
  identical(schuemie$p, as.numeric(xlsx[["p-value"]])),
  identical(schuemie$ci_lower, as.numeric(xlsx[["Lower bound of 95% CI"]])),
  identical(schuemie$ci_upper, as.numeric(xlsx[["Upper bound of 95% CI"]]))
)
schuemie <- schuemie %>% mutate(worksheet_row = row_number() + 2L, .before = 1)
issues <- schuemie %>%
  add_count(studyid, ratio, p, ci_lower, ci_upper, name = "same_input_rows") %>%
  mutate(
    unlabelled_url = xlsx[[20]], unlabelled_number = xlsx[[21]],
    zero_p = !is.na(p) & p == 0,
    significance_disagrees = !is.na(z) &
      ((abs(z) > qnorm(0.975)) != source_significant),
    invalid_ci = !is.na(ci_lower) &
      (ci_lower <= 0 | ci_upper <= ci_lower | ratio < ci_lower | ratio > ci_upper)
  ) %>%
  filter(same_input_rows > 1L | zero_p | significance_disagrees | invalid_ci |
           !is.finite(source_se) | source_se <= 0 |
           !is.na(unlabelled_url) | !is.na(unlabelled_number))
write.csv(issues, file.path(audit_dir, "source_rows_for_review.csv"),
          row.names = FALSE, na = "")

print(with(schuemie, table(z_source, significant = abs(z) > qnorm(0.975),
                           source_significant, useNA = "ifany")))

# Filter the full files by PMID before joining at result level.
pmids <- unique(schuemie$studyid)
barnett <- readRDS("data/BarnettWren.rds") %>%
  mutate(reference_row = row_number()) %>%
  filter(pubmed %in% pmids) %>%
  transmute(studyid = as.character(pubmed), reference_row, ref_ratio = mean,
            ref_lower = lower, ref_upper = upper, ref_ci_level = ci.level,
            ref_source = source, ref_mistake = mistake)

head <- readRDS("data/Head.rds") %>%
  mutate(reference_row = row_number()) %>%
  filter(pmid %in% pmids) %>%
  transmute(studyid = as.character(pmid), reference_row, ref_p = p.value,
            ref_operator = as.character(operator), ref_source = section)

jager <- readRDS("data/JagerLeek.rds") %>%
  mutate(reference_row = row_number()) %>%
  filter(pubmedID %in% pmids) %>%
  transmute(studyid = as.character(pubmedID), reference_row, ref_p = pvalue,
            ref_operator = if_else(pvalueTruncated == "1", "<", "="))

chavalarias <- readRDS("data/Chavalarias.rds") %>%
  mutate(reference_row = row_number()) %>%
  filter(studyid %in% pmids) %>%
  transmute(studyid = as.character(studyid), reference_row, ref_p = p,
            ref_operator = as.character(operator), ref_source = source,
            ref_p_format = p_format)

# Identical numeric triples are strong evidence, even if mentioned twice in
# the same paper. Equal scalar p-values are leads for reviewing the source text.
ratio_matches <- schuemie %>%
  filter(!is.na(ci_lower), !is.na(ci_upper)) %>%
  inner_join(barnett, by = "studyid", relationship = "many-to-many") %>%
  filter(near(ratio, ref_ratio), near(ci_lower, ref_lower),
         near(ci_upper, ref_upper)) %>%
  mutate(evidence = if_else(
    !ref_mistake & (is.na(ref_ci_level) | near(ref_ci_level, 0.95)),
    "same ratio and interval", "same numbers with source qualification"
  ))

p_matches <- bind_rows(Head = head, JagerLeek = jager,
                       Chavalarias = chavalarias, .id = "dataset") %>%
  filter(!is.na(ref_p), ref_p > 0) %>%
  inner_join(filter(schuemie, !is.na(p), p > 0), by = "studyid",
             relationship = "many-to-many") %>%
  filter(ref_p == p) %>%
  mutate(evidence = "same numeric p-value")

write.csv(ratio_matches, file.path(audit_dir, "shared_ratio_intervals.csv"),
          row.names = FALSE, na = "")
write.csv(p_matches, file.path(audit_dir, "shared_p_values.csv"),
          row.names = FALSE, na = "")

shared <- bind_rows(BarnettWren = select(barnett, studyid),
                    Head = select(head, studyid), JagerLeek = select(jager, studyid),
                    Chavalarias = select(chavalarias, studyid), .id = "dataset") %>%
  distinct()
combined <- readRDS("BEAR.rds")
combined_shared <- combined %>%
  filter(dataset %in% shared$dataset, studyid %in% pmids) %>%
  distinct(dataset, studyid)

print(count(shared, dataset, name = "shared_pmids_full"))
print(count(combined_shared, dataset, name = "shared_pmids_combined"))
print(ratio_matches %>% group_by(evidence) %>%
        summarise(pairs = n(), estimates = n_distinct(worksheet_row),
                  pmids = n_distinct(studyid), .groups = "drop"))
print(p_matches %>% group_by(dataset) %>%
        summarise(pairs = n(), estimates = n_distinct(worksheet_row),
                  pmids = n_distinct(studyid), .groups = "drop"))

coverage <- schuemie %>%
  mutate(in_full = studyid %in% shared$studyid,
         in_combined = studyid %in% combined_shared$studyid) %>%
  group_by(in_full, in_combined) %>%
  summarise(pmids = n_distinct(studyid), estimates = n(),
            usable_z = sum(!is.na(z)), .groups = "drop")
print(coverage)
write.csv(coverage, file.path(audit_dir, "coverage.csv"), row.names = FALSE)
