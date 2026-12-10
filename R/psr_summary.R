# Apply the PSR calculations to each fit and assemble the release table.

summarise_mixture_psr <- function(mfl, observed) {
  dataset_seed <- function(dataset, z_star) {
    chars <- utf8ToInt(paste0(dataset, "|", z_star))
    sum(chars * seq_along(chars)) %% .Machine$integer.max
  }

  imap_dfr(mfl, function(fit, dataset) {
    draws <- withr::with_seed(dataset_seed(dataset, 0), powsignrep(fit, N = 2e5))
    signif_draws <- withr::with_seed(dataset_seed(dataset, 1.959),
                                     powsignrep(fit, z_star = 1.959, N = 2e5))
    at_threshold <- gap_vec_fit(1.96, fit)

    tibble(
      dataset, omega = fit$omega[1], assurance = mean(draws$power),
      pos_80pct = sum(draws$power > .8) / nrow(draws),
      pos_80pct_signif = mean(abs(draws$snr[abs(draws$z) > 1.96]) > 2.8),
      pos_80pct_196 = pos_thresh_vec_fit(1.96, fit, pos_thresh = .8),
      replication = mean(draws$rep), repl_196 = at_threshold$rep,
      repl_signif = mean(signif_draws$rep),
      sign = mean(draws$sgn), sign_196 = at_threshold$sgn,
      sign_signif = mean(signif_draws$sgn)
    )
  }) %>%
    left_join(observed, by = "dataset") %>%
    relocate(prop_signif, .after = dataset) %>%
    arrange(dataset) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3)))
}
