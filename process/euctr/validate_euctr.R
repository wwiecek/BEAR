# Check the extracted analyses and the BEAR inclusion rule.

validate_euctr <- function(candidate, endpoints, reported) {
  survival <- filter(candidate, trial_id == "2010-024468-16")
  survival_endpoints <- filter(endpoints, id == "2010-024468-16-FR")
  stopifnot(
    identical(survival_endpoints$n_reported_analyses, c(0L, 2L, 1L)),
    identical(survival$effect_id,
              paste0("2010-024468-16/", c("endpoint-2/analysis-1",
                                        "endpoint-2/analysis-2",
                                        "endpoint-3/analysis-1"))),
    all(survival$enrollment == 643L),
    identical(survival$analysis_title[1:2],
              c("Unstratified Analysis", "Stratified Analysis")),
    identical(survival$pval, c(0.8183, 0.5256, 0.9207)),
    survival$groups[1] == survival$groups[2],
    n_distinct(survival$effect_id) == 3L,
    n_distinct(survival$endpoint_time_frame) == 2L
  )

  comparisons <- filter(candidate, trial_id == "2005-002392-32")
  group_titles <- lapply(comparisons$groups, function(x) jsonlite::fromJSON(x)$title)
  stopifnot(
    nrow(comparisons) == 2L, all(grepl("/endpoint-1/", comparisons$effect_id)),
    identical(comparisons$estimate, c(0.31, 0.27)),
    identical(intersect(group_titles[[1]], group_titles[[2]]), "Placebo + MTX"),
    all(comparisons$analysis_population == "overall")
  )

  subgroup <- filter(candidate, effect_id == "2004-000948-25/endpoint-1/analysis-1")
  stopifnot(
    nrow(subgroup) == 1L, subgroup$analysis_population == "subgroup",
    all(jsonlite::fromJSON(subgroup$groups)$type == "SBJ_ANALYSIS_SET_TYPE.subgroup"),
    is.na(subgroup$n),
    !anyDuplicated(reported[c("id", "endpoint_order", "analysis_order")]),
    identical(candidate$effect_id, reported$effect_id[!is.na(reported$z)]),
    all(candidate %>% count(trial_id, n_effect_rows_per_study) %>%
          transmute(correct = n == n_effect_rows_per_study) %>% pull(correct))
  )

  ordinary_arms <- filter(candidate, effect_id == "2006-000987-10/endpoint-1/analysis-2")
  omnibus <- filter(candidate, effect_id == "2005-003129-23/endpoint-1/analysis-1")
  overlapping_arms <- filter(candidate, effect_id == "2023-001124-42/endpoint-8/analysis-3")
  stopifnot(
    nrow(ordinary_arms) == 1L, ordinary_arms$analysis_population == "unresolved",
    ordinary_arms$enrollment == 158L, ordinary_arms$n == 153L,
    ordinary_arms$n_t == 75L, ordinary_arms$n_c == 78L,
    nrow(omnibus) == 1L, nrow(jsonlite::fromJSON(omnibus$groups)) == 3L,
    omnibus$n == 197L, is.na(omnibus$n_t), is.na(omnibus$n_c),
    identical(is.na(candidate$n_t), is.na(candidate$n_c)),
    all(candidate$n_t + candidate$n_c == candidate$n, na.rm = TRUE),
    nrow(overlapping_arms) == 1L, is.na(overlapping_arms$n)
  )

  # Audit positions stay internal. Keep the rule for z bounds in the public file.
  p_based <- filter(candidate, z_source == "p")
  ci_based <- filter(candidate, z_source == "ci")
  stopifnot(
    !any(c("collection", "record_ids", "endpoint_id", "analysis_id",
           "endpoint_order", "analysis_order", "endpoint_key", "analysis_key",
           "allocation_raw", "z_ci",
           "z_p") %in% names(candidate)),
    identical(candidate$allocation %in% "RANDOMIZED",
              candidate$randomisation == "randomised"),
    all(na.omit(candidate$allocation) %in% c("RANDOMIZED", "NON_RANDOMIZED")),
    all(is.na(p_based$se)), all(ci_based$se > 0),
    all(ci_based$z_operator == "="),
    all(p_based$z_operator[p_based$trunc %in% c("<", "<=", "≤")] == ">"),
    all(p_based$z_operator[p_based$trunc %in% c(">", ">=", "≥")] == "<")
  )

  # Evaluate the actual EUCTR statement with trial sizes on either side of 20.
  build <- parse("workflow/build_bear.R")
  euctr <- Filter(function(expr) is.call(expr) && length(expr) == 3L &&
                    identical(expr[[1]], as.name("<-")) &&
                    identical(expr[[2]], quote(dtlist[["euctr"]])), build)
  stopifnot(length(euctr) == 1L)
  local({
    dtlist <- list()
    readRDS <- function(file) {
      candidate[rep(1L, 42L), ] %>%
        mutate(trial_id = rep(c("19 effects", "20 effects", "unknown", "conflict",
                                "non-randomised"), c(19L, 20L, 1L, 1L, 1L)),
               study_type = "INTERVENTIONAL",
               randomisation = c(rep("randomised", 39L), "unknown", "conflicting",
                                 "non_randomised"),
               n_effect_rows_per_study = rep(c(19L, 20L, 1L, 1L, 1L),
                                             c(19L, 20L, 1L, 1L, 1L)))
    }
    eval(euctr[[1]])
    stopifnot(nrow(dtlist$euctr) == 19L, all(dtlist$euctr$studyid == "19 effects"))
  })
  cat("EUCTR extraction and cutoff checks passed.\n")
}
