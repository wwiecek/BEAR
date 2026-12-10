# Check percent units and unit-invariant CI selection for trial estimates.
source("R/z_derivation_helpers.R")

ratio <- derive_trial_z(
  estimate = c(1.01, 1.01, 1.01, 101, 101, 101),
  lower = c(rep(.918, 3), rep(91.8, 3)),
  upper = c(rep(1.11, 3), rep(111, 3)),
  p_value = rep(NA_real_, 6),
  ci_level = rep(90, 6),
  measure_label = c(
    "Ratio of Geometric LS Mean and 90% CI", "Cmax 90% fed/fasted ratio",
    "Ratio of percentage decrease", "Geometric mean ratio (%)",
    "Ratio (%) of adjusted means", "Test/Ref Ratio of LS Means x 100"
  )
)
stopifnot(
  identical(ratio$percent_rescaled, c(rep(FALSE, 3), rep(TRUE, 3))),
  all(ratio$scale == "log"),
  isTRUE(all.equal(ratio$b, rep(log(1.01), 6))),
  isTRUE(all.equal(ratio$z, rep(ratio$z[1], 6))),
  ratio$z[1] > 0, ratio$z[1] < .2
)

additive <- derive_trial_z(
  estimate = c(-9, -9, 10, 10),
  lower = c(-13, -13, 5, 5),
  upper = c(-4, -4, 15, 15),
  p_value = c(.01, .01, NA_real_, NA_real_),
  measure_label = c("Mean Difference", "Difference % (cTIV - eTIV)",
                    "Mean Difference and 95% CI", "Treatment difference (%)")
)
stopifnot(
  identical(additive$percent_rescaled, c(FALSE, TRUE, FALSE, TRUE)),
  identical(additive$use_ci, c(FALSE, FALSE, TRUE, TRUE)),
  identical(additive$sym_ratio[c(1, 3)], additive$sym_ratio[c(2, 4)]),
  identical(additive$z[c(1, 3)], additive$z[c(2, 4)]),
  identical(additive$b[c(1, 3)] / 100, additive$b[c(2, 4)]),
  identical(additive$se[c(1, 3)] / 100, additive$se[c(2, 4)])
)
message("Trial percentage derivation checks passed.")
