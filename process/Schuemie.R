# Prepare the ratio estimates from abstracts in Schuemie et al.'s Appendix G.
library(dplyr)
library(readxl)
source("R/write_summary.R")

# Row 1 groups columns. Row 2 contains the individual column labels.
appendix <- read_excel(
  "data_raw/Schuemie2014/appendix g revision.xlsx", sheet = "NeatTable",
  skip = 1, col_types = "text", .name_repair = "minimal"
)
significance_header <- "Statistically significant (P < 0.05)"
stopifnot(identical(names(appendix), c(
  "Authors", "Title", "Journal", "URL", "Link", "PMID", "Publi-cation year",
  "Effect estimate", "p-value", "Lower bound of 95% CI", "Upper bound of 95% CI",
  significance_header, "Standard Error (derived)",
  "p-value assuming small bias", significance_header,
  "p-value assuming medium bias", significance_header,
  "p-value assuming large bias", significance_header, "", ""
)))
names(appendix) <- c(
  "authors", "title", "journal", "source_url", "link_label", "pmid", "year",
  "ratio", "p", "ci_lower", "ci_upper", "source_significant", "source_se",
  "p_small_bias", "significant_small_bias", "p_medium_bias",
  "significant_medium_bias", "p_large_bias", "significant_large_bias",
  "unlabelled_url", "unlabelled_number"
)

# Use the width of a plausible Wald interval on the log-ratio scale.
critical_value <- qnorm(0.975)
schuemie <- appendix %>%
  mutate(
    estimate_id = row_number() + 2L, studyid = pmid, year = as.integer(year),
    across(c(ratio, p, ci_lower, ci_upper, source_se, p_small_bias,
             p_medium_bias, p_large_bias), as.numeric),
    across(c(source_significant, significant_small_bias, significant_medium_bias,
             significant_large_bias), as.logical),
    method = "observational", measure = "ratio", effect_scale = "log",
    b = log(ratio), lower_distance = b - log(ci_lower),
    upper_distance = log(ci_upper) - b,
    use_ci = is.finite(lower_distance) & is.finite(upper_distance) &
      lower_distance > 0 & upper_distance > 0 &
      pmin(lower_distance, upper_distance) >
        0.8 * pmax(lower_distance, upper_distance),
    invalid_order = !is.na(ci_lower) & !is.na(ci_upper) & ci_upper <= ci_lower,
    # Positive p-values are provisional point values. Operators are absent.
    use_p = !use_ci & !invalid_order & !is.na(p) & p > 0 & p <= 1,
    se = if_else(use_ci, (lower_distance + upper_distance) /
                   (2 * critical_value), NA_real_),
    z = case_when(
      use_ci ~ b / se,
      use_p ~ if_else(b < 0, -1, 1) * qnorm(p / 2, lower.tail = FALSE)
    ),
    z_source = case_when(use_ci ~ "ci", use_p ~ "p"),
    z_operator = if_else(is.na(z), NA_character_, "=")
  ) %>%
  select(estimate_id, studyid, pmid, authors, title, journal, source_url, year,
         method, measure, effect_scale, ratio, p, ci_lower, ci_upper, b, se, z,
         z_source, z_operator, source_se, source_significant, p_small_bias,
         significant_small_bias, p_medium_bias, significant_medium_bias,
         p_large_bias, significant_large_bias)

stopifnot(
  nrow(schuemie) == 12467L, n_distinct(schuemie$pmid) == 4969L,
  !anyDuplicated(schuemie$estimate_id), all(grepl("^[0-9]+$", schuemie$pmid)),
  all(schuemie$year %in% 2002:2012), all(is.finite(schuemie$b)),
  sum(schuemie$p == 0, na.rm = TRUE) == 327L,
  sum(schuemie$z_source == "ci", na.rm = TRUE) == 10288L,
  sum(schuemie$z_source == "p", na.rm = TRUE) == 1139L,
  sum(is.na(schuemie$z)) == 1040L,
  all(is.finite(na.omit(schuemie$se))), all(na.omit(schuemie$se) > 0),
  all(is.finite(na.omit(schuemie$z)))
)
save_rds_summary(schuemie, "data/Schuemie.rds")
