# Run from the BEAR root: Rscript --vanilla tests/test_mix.R
# Check tail probabilities, parameter counts and selection across starts.
source("R/mix.R")

stopifnot(isTRUE(all.equal(log1mexp(-1e-20), log(-expm1(-1e-20)))),
          isTRUE(all.equal(log1mexp(-100), log1p(-exp(-100)))))

# With identical component scales the mixture is a single half-normal.
par <- c(.25, .25, .25, rep(1, 4), .5)
cut <- qnorm(.975)
normaliser <- .05 + .5 * .95
for (z in c(1, cut, 3, 25, 1000)) {
  tail <- log(2) + pnorm(z, lower.tail = FALSE, log.p = TRUE)
  if (z < cut) tail <- log(.05 + .5 * (2 * pnorm(cut) - 2 * pnorm(z)))
  actual <- loglik_op(par, z, ">", 4, 1)
  stopifnot(is.finite(actual),
            isTRUE(all.equal(actual, -tail + log(normaliser))))
}

set.seed(31)
z <- abs(c(rnorm(70), rnorm(25, sd = 3), rnorm(5, sd = 10)))
op <- rep("=", length(z))
weights <- rep(1, length(z))

for (mode in c("constr", "unconstr")) {
  optimise <- if (mode == "constr") optimise_mixture else optimise_mixture_unconstr
  set.seed(1990)
  runs <- lapply(1:3, function(i)
    optimise(z, op, weights, random_start = i > 1))
  for (fit in runs) {
    par <- c(fit$p[1:3], fit$sigma, fit$omega[1])
    nll <- loglik_op(par, z, op, 4, weights)
    stopifnot(isTRUE(all.equal(fit$AIC[1], 16 + 2 * nll)),
              isTRUE(all.equal(fit$BIC[1], 8 * log(sum(weights)) + 2 * nll)))
  }
  set.seed(1990)
  best <- fit_mixture(z, op, weights = weights, mode = mode, n_runs = 3)
  stopifnot(best$AIC[1] == min(vapply(runs, function(x) x$AIC[1], numeric(1))))
  one <- fit_mixture(z, op, weights = weights, mode = mode)
  stopifnot(identical(one[names(runs[[1]])], runs[[1]]))
}

for (n in c(0, -1, 1.5, NA, Inf)) {
  bad <- try(fit_mixture(z, op, weights = weights, n_runs = n), silent = TRUE)
  stopifnot(inherits(bad, "try-error"))
}
cat("Mixture checks passed.\n")
