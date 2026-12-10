# Check correlation preparation, scale preservation and boundary handling.
source("R/z_derivation_helpers.R")

prepared <- derive_correlation_z(c(-.5, 0, .5), n = 100)
stopifnot(isTRUE(all.equal(prepared$b, c(-0.549306144334, 0, 0.549306144334))),
          isTRUE(all.equal(prepared$se, rep(0.101534616513, 3))),
          isTRUE(all.equal(prepared$z, c(-5.410038105199, 0, 5.410038105199))))

# Supplied Fisher effects, including effects above one, retain their SEs.
supplied <- derive_correlation_z(c(-1.5, 0, 2), se = c(.2, .1, .5),
                                 effect_scale = "fisher_z")
stopifnot(identical(supplied$b, c(-1.5, 0, 2)),
          identical(supplied$se, c(.2, .1, .5)),
          identical(supplied$z, c(-7.5, 0, 4)))

# A raw SE can be propagated when n is absent; valid n takes precedence.
converted <- derive_correlation_z(.5, se = .075)
with_n <- derive_correlation_z(.5, n = 100, se = .075)
stopifnot(isTRUE(all.equal(converted$se, .1)),
          isTRUE(all.equal(with_n$se, 0.101534616513)))

boundary <- suppressWarnings(derive_correlation_z(c(-1, 1), n = 100))
invalid <- derive_correlation_z(c(1.1, NA, .5), n = c(100, 100, 3))
stopifnot(identical(boundary$z, c(-Inf, Inf)),
          all(is.na(invalid$z)),
          inherits(try(derive_correlation_z(.5, effect_scale = "unclear"),
                       silent = TRUE), "try-error"))
message("Correlation derivation checks passed.")
