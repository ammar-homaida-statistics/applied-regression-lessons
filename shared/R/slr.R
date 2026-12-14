# slr.R — simple linear regression: estimation, inference, intervals, simulation.
# Used by Lesson 1 (text and app). Base R only (runs in webR).
#
# Model: Y_i = beta0 + beta1 * x_i + e_i,  x fixed,  E(e_i) = 0,  Var(e_i) = sigma^2,
# errors uncorrelated; normality is needed only for the exact t-based inference.

# Least-squares fit ------------------------------------------------------------
# Returns every quantity used in the lesson, computed from the textbook formulas.
slr_fit <- function(x, y) {
  if (!is.numeric(x) || !is.numeric(y)) stop("x and y must be numeric.")
  if (length(x) != length(y)) stop("x and y must have the same length.")
  if (!all(is.finite(x)) || !all(is.finite(y))) stop("x and y must be finite (no NA, NaN or Inf).")
  n <- length(x)
  if (n < 3L) stop("At least 3 observations are needed (n - 2 > 0).")

  xbar <- mean(x)
  ybar <- mean(y)
  Sxx  <- sum((x - xbar)^2)
  if (Sxx <= 1e-12 * max(1, sum(x^2))) stop("x has zero variance; the slope is not identifiable.")
  Sxy  <- sum((x - xbar) * (y - ybar))
  Syy  <- sum((y - ybar)^2)

  b1 <- Sxy / Sxx                       # slope
  b0 <- ybar - b1 * xbar                # intercept
  fitted <- b0 + b1 * x
  resid  <- y - fitted

  SSE <- sum(resid^2)
  SST <- Syy
  SSR <- sum((fitted - ybar)^2)
  df  <- n - 2L
  s2  <- SSE / df                       # unbiased estimator of sigma^2
  R2  <- if (SST > 0) SSR / SST else NA_real_

  structure(list(
    n = n, df = df, x = x, y = y,
    xbar = xbar, ybar = ybar, Sxx = Sxx, Sxy = Sxy, Syy = Syy,
    b0 = b0, b1 = b1, fitted = fitted, resid = resid,
    SSE = SSE, SSR = SSR, SST = SST, s2 = s2, s = sqrt(s2), R2 = R2,
    se_b1 = sqrt(s2 / Sxx),
    se_b0 = sqrt(s2 * (1 / n + xbar^2 / Sxx)),
    cov_b0_b1 = -xbar * s2 / Sxx
  ), class = "slr_fit")
}

slr_coef <- function(fit) c(intercept = fit$b0, slope = fit$b1)

# Inference about the slope ----------------------------------------------------
# t-test of H0: beta1 = beta1_null and a two-sided confidence interval, t with n - 2 df.
slr_slope_inference <- function(fit, level = 0.95, beta1_null = 0) {
  stopifnot(inherits(fit, "slr_fit"), level > 0, level < 1)
  t_stat <- (fit$b1 - beta1_null) / fit$se_b1
  p_val  <- 2 * stats::pt(-abs(t_stat), df = fit$df)
  q      <- stats::qt(1 - (1 - level) / 2, df = fit$df)
  list(estimate = fit$b1, se = fit$se_b1, t = t_stat, df = fit$df, p_value = p_val,
       level = level, lower = fit$b1 - q * fit$se_b1, upper = fit$b1 + q * fit$se_b1)
}

# Intervals at x0 --------------------------------------------------------------
# "confidence": for the mean response beta0 + beta1 * x0
#   se = s * sqrt(1/n + (x0 - xbar)^2 / Sxx)
# "prediction": for a new observation Y0 at x0
#   se = s * sqrt(1 + 1/n + (x0 - xbar)^2 / Sxx)
# Vectorised in x0.
slr_interval <- function(fit, x0, level = 0.95, type = c("confidence", "prediction")) {
  stopifnot(inherits(fit, "slr_fit"), is.numeric(x0), level > 0, level < 1)
  type <- match.arg(type)
  h    <- 1 / fit$n + (x0 - fit$xbar)^2 / fit$Sxx
  se   <- fit$s * sqrt(h + if (type == "prediction") 1 else 0)
  yhat <- fit$b0 + fit$b1 * x0
  q    <- stats::qt(1 - (1 - level) / 2, df = fit$df)
  data.frame(x0 = x0, fit = yhat, lwr = yhat - q * se, upr = yhat + q * se,
             se = se, width = 2 * q * se)
}

# Simulation helpers (used by the app and the lesson) --------------------------
# x is held fixed; only the errors are redrawn (matches the fixed-x model).
slr_simulate_y <- function(x, beta0, beta1, sigma) {
  stopifnot(is.numeric(x), sigma >= 0)
  beta0 + beta1 * x + stats::rnorm(length(x), mean = 0, sd = sigma)
}

# Share of R confidence intervals for beta1 that contain the true beta1.
# Returns the coverage, its Monte Carlo standard error and R.
slr_slope_coverage <- function(x, beta0, beta1, sigma, R = 200L, level = 0.95) {
  stopifnot(R >= 1, sigma > 0)
  hit <- logical(R)
  for (r in seq_len(R)) {
    y   <- slr_simulate_y(x, beta0, beta1, sigma)
    inf <- slr_slope_inference(slr_fit(x, y), level = level)
    hit[r] <- inf$lower <= beta1 && beta1 <= inf$upper
  }
  p <- mean(hit)
  list(coverage = p, mc_se = sqrt(p * (1 - p) / R), R = R, level = level)
}

# App sample (Lesson 1 app) ----------------------------------------------------
# Deterministic draw for the app: x and standardised errors z for a given seed.
#   sample_id = 0: set.seed(seed); x <- runif(n, 0, 10); z <- rnorm(n)
#   sample_id = k: the (k + 1)-th block of n standard normals after x
#                  ("New sample" clicked k times); x is unchanged.
# The response is y = beta0 + beta1 * x + sigma * z (slr_app_y). For
# sample_id = 0 this is identical to the lesson's base-R recipe
#   set.seed(seed); x <- runif(n, 0, 10); y <- beta0 + beta1 * x + rnorm(n, 0, sigma)
# because rnorm(n, 0, sigma) is computed as sigma * (standard normal draw).
# Keeping z fixed while beta1 or sigma change shows the effect of that change alone.
# Side effect: resets the global random-number stream (set.seed).
slr_app_sample <- function(seed, n, sample_id = 0L) {
  stopifnot(is.numeric(seed), length(seed) == 1L, is.finite(seed),
            n >= 3, sample_id >= 0)
  n <- as.integer(n)
  set.seed(seed)
  x <- stats::runif(n, 0, 10)
  z <- stats::rnorm(n * (as.integer(sample_id) + 1L))
  list(x = x, z = utils::tail(z, n), seed = seed, sample_id = sample_id)
}

slr_app_y <- function(smp, beta0, beta1, sigma) {
  stopifnot(sigma >= 0)
  beta0 + beta1 * smp$x + sigma * smp$z
}
