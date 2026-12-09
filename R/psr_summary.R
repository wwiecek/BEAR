# Summarise fitted mixtures and observed significance rates.
dataset_seed <- function(dataset, z_star) {
  chars <- utf8ToInt(paste0(dataset, "|", z_star))
  sum(chars * seq_along(chars)) %% .Machine$integer.max
}

with_seed <- function(seed, expr) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if(had_seed)
    old_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    if(had_seed)
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(seed)
  force(expr)
}

summarise_mixture_psr <- function(mfl, observed) {
  psr_draw_n <- 2e5
  df_psr <- imap_dfr(
    mfl,
    ~ with_seed(dataset_seed(.y, 0),
                powsignrep(.x, N = psr_draw_n)),
    .id = "dataset"
  )
  # Draw conditional on significance for the sign and replication summaries.
  df_psr196 <- imap_dfr(
    mfl,
    ~ with_seed(dataset_seed(.y, 1.959),
                powsignrep(.x, z_star = 1.959, N = psr_draw_n)),
    .id = "dataset"
  )

  # Table with study summaries ------
  summarise_psr <- function(df)
    df %>%
    group_by(dataset) %>%
    summarise(
      assurance = mean(power),
      pos_80pct = sum(power > .8)/n(),
      pos_80pct_signif = mean(abs(snr[abs(z) > 1.96]) > 2.8),
      sign = mean(sgn),
      replication = mean(rep))

  summarise_psr(df_psr) %>%
    left_join(summarise_psr(df_psr196) %>%
                transmute(dataset,
                          sign_signif = sign,
                          repl_signif = replication)
              , by = "dataset") %>%
    left_join(observed, by = "dataset") %>%
    rowwise() %>%
    mutate(omega = mfl[[dataset]]$omega[1],
           pos_80pct_196 = pos_thresh_vec_fit(1.96, mfl[[dataset]], pos_thresh = .8),
           sign_196 = gap_vec_fit(1.96, mfl[[dataset]])$sgn,
           repl_196 = gap_vec_fit(1.96, mfl[[dataset]])$rep) %>%
    ungroup() %>%
    select(dataset, prop_signif, omega, assurance,
           pos_80pct, pos_80pct_signif, pos_80pct_196,
           replication, repl_196, repl_signif,
           sign, sign_196, sign_signif) %>%
    mutate_if(is.numeric, function(x) round(x, 3)) #to make csv readable
}
