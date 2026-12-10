# Use the same matching and weights as the previous combined BEAR workflow.
replication_mixture_inputs <- function() {
  bear_list <- readRDS("replications/BEAR_replications.rds") %>%
    mutate(z_operator = ifelse(is.na(z_operator), "=", z_operator)) %>%
    split(., .$dataset) %>%
    lapply(calc_study_weights)

  # Add original-study distributions for the replication datasets.
  original_bear_list <- list(
    "SCORE original" = bear_list[["SCORE_replications"]],
    "Many Labs original" = bear_list[["ManyLabs2"]] %>%
      distinct(metaid, .keep_all = TRUE) %>%
      mutate(studyid = metaid),
    "OSC original" = bear_list[["OSC"]]
  ) %>%
    map(~ .x %>%
          filter(!is.na(orig.z)) %>%
          transmute(
            metaid, studyid, method, measure, subset,
            z = orig.z,
            b = orig.b,
            se = orig.se,
            year, topic,
            ss = orig.ss,
            z_operator = ifelse(is.na(orig.z_operator), "=", orig.z_operator),
            p = orig.p,
            outcome_group, source
          ) %>%
          calc_study_weights())

  lapply(c(bear_list, original_bear_list), thin_df)
}
