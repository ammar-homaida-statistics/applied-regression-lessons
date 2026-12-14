# Tests for shared/R/slr.R. Every formula displayed in Lesson 1 is checked here,
# against base R (lm, summary, confint, predict) or by Monte Carlo against theory.

make_data <- function(n = 40, seed = 2026) {
  set.seed(seed)
  x <- runif(n, 0, 10)
  y <- 2 + 1.5 * x + rnorm(n, sd = 2)
  data.frame(x = x, y = y)
}

test_that("estimates, s, R2 and standard errors agree with lm()", {
  d   <- make_data()
  fit <- slr_fit(d$x, d$y)
  m   <- lm(y ~ x, data = d)
  sm  <- summary(m)
  expect_equal(unname(slr_coef(fit)), unname(coef(m)))
  expect_equal(fit$s, sigma(m))
  expect_equal(fit$R2, sm$r.squared)
  expect_equal(fit$se_b1, sm$coefficients["x", "Std. Error"])
  expect_equal(fit$se_b0, sm$coefficients["(Intercept)", "Std. Error"])
  expect_equal(fit$cov_b0_b1, vcov(m)["(Intercept)", "x"])
  expect_equal(fit$fitted, unname(fitted(m)))
  expect_equal(fit$resid, unname(resid(m)))
})

test_that("cars: coefficients match the published lm(dist ~ speed) fit", {
  fit <- slr_fit(cars$speed, cars$dist)
  expect_equal(unname(slr_coef(fit)), c(-17.579095, 3.932409), tolerance = 1e-6)
  expect_equal(unname(slr_coef(fit)), unname(coef(lm(dist ~ speed, data = cars))))
})

test_that("algebraic properties of the least-squares line", {
  fit <- slr_fit(make_data()$x, make_data()$y)
  scale <- sum(abs(fit$y))
  expect_lt(abs(sum(fit$resid)), 1e-10 * scale)                       # sum e_i = 0
  expect_lt(abs(sum(fit$x * fit$resid)), 1e-10 * scale * max(fit$x))   # sum x_i e_i = 0
  expect_equal(fit$b0 + fit$b1 * fit$xbar, fit$ybar)                   # line through (xbar, ybar)
  expect_equal(fit$SST, fit$SSR + fit$SSE)                             # SST = SSR + SSE
  r <- cor(fit$x, fit$y)
  expect_equal(fit$b1, r * sd(fit$y) / sd(fit$x))                      # b1 = r * sy / sx
  expect_equal(fit$R2, r^2)                                            # R2 = r^2
  expect_equal(fit$SSR, fit$b1 * fit$Sxy)                              # SSR = b1 * Sxy
})

test_that("slope test and confidence interval agree with summary() and confint()", {
  d   <- make_data()
  m   <- lm(y ~ x, data = d)
  inf <- slr_slope_inference(slr_fit(d$x, d$y), level = 0.90)
  expect_equal(inf$t, summary(m)$coefficients["x", "t value"])
  expect_equal(inf$p_value, summary(m)$coefficients["x", "Pr(>|t|)"])
  expect_equal(c(inf$lower, inf$upper), unname(confint(m, "x", level = 0.90)[1, ]))
  expect_equal(inf$df, 38L)
})

test_that("confidence and prediction intervals agree with predict()", {
  d   <- make_data()
  m   <- lm(y ~ x, data = d)
  fit <- slr_fit(d$x, d$y)
  x0  <- c(0, 2.5, mean(d$x), 9, 15)
  for (type in c("confidence", "prediction")) {
    ours <- slr_interval(fit, x0, level = 0.99, type = type)
    ref  <- predict(m, newdata = data.frame(x = x0), interval = type, level = 0.99, se.fit = TRUE)
    expect_equal(ours$fit, unname(ref$fit[, "fit"]))
    expect_equal(ours$lwr, unname(ref$fit[, "lwr"]))
    expect_equal(ours$upr, unname(ref$fit[, "upr"]))
  }
  # se.fit from predict() is the confidence-interval standard error
  ref <- predict(m, newdata = data.frame(x = x0), se.fit = TRUE)
  expect_equal(slr_interval(fit, x0, type = "confidence")$se, unname(ref$se.fit))
  # prediction se^2 = confidence se^2 + s^2
  ci <- slr_interval(fit, x0, type = "confidence")
  pint <- slr_interval(fit, x0, type = "prediction")
  expect_equal(pint$se^2, ci$se^2 + fit$s2)
  # both intervals are narrowest at x0 = xbar
  w <- slr_interval(fit, seq(min(d$x), max(d$x), length.out = 201), type = "prediction")$width
  expect_equal(min(w), slr_interval(fit, fit$xbar, type = "prediction")$width, tolerance = 1e-3)
})

test_that("Monte Carlo: b1 unbiased, Var(b1) = sigma^2/Sxx, E(s^2) = sigma^2", {
  set.seed(11)
  n <- 25; beta0 <- 1; beta1 <- 2; sigma <- 3; R <- 4000
  x <- runif(n, 0, 10)                 # fixed design
  Sxx <- sum((x - mean(x))^2)
  b1 <- s2 <- numeric(R)
  for (r in seq_len(R)) {
    fit   <- slr_fit(x, slr_simulate_y(x, beta0, beta1, sigma))
    b1[r] <- fit$b1
    s2[r] <- fit$s2
  }
  v_theory <- sigma^2 / Sxx
  expect_lt(abs(mean(b1) - beta1), 4 * sqrt(v_theory / R))            # unbiasedness
  expect_lt(abs(var(b1) / v_theory - 1), 4 * sqrt(2 / (R - 1)))       # variance formula
  expect_lt(abs(mean(s2) - sigma^2), 4 * sd(s2) / sqrt(R))            # E(SSE/(n-2)) = sigma^2
})

test_that("coverage of the 95% slope interval is close to 95%", {
  set.seed(7)
  x   <- runif(30, 0, 10)
  cov <- slr_slope_coverage(x, beta0 = 2, beta1 = 1, sigma = 2, R = 1000, level = 0.95)
  expect_lt(abs(cov$coverage - 0.95), 4 * sqrt(0.95 * 0.05 / 1000))
  expect_equal(cov$mc_se, sqrt(cov$coverage * (1 - cov$coverage) / 1000))
})

test_that("invalid input is refused", {
  expect_error(slr_fit(rep(1, 5), 1:5), "zero variance")
  expect_error(slr_fit(1:2, 1:2), "At least 3")
  expect_error(slr_fit(c(1, NA, 3), 1:3), "finite")
  expect_error(slr_fit(1:3, 1:4), "same length")
})

test_that("app sample: default view equals the lesson's base-R recipe", {
  smp <- slr_app_sample(seed = 2026, n = 50, sample_id = 0)
  set.seed(2026)
  x <- runif(50, 0, 10)
  y <- 2 + 1 * x + rnorm(50, 0, 2)
  expect_identical(smp$x, x)
  expect_identical(slr_app_y(smp, beta0 = 2, beta1 = 1, sigma = 2), y)
  # and the course simulation function gives the same y
  set.seed(2026)
  x2 <- runif(50, 0, 10)
  expect_identical(slr_simulate_y(x2, 2, 1, 2), y)
})

test_that("app sample: New sample keeps x and redraws z deterministically", {
  s0 <- slr_app_sample(2026, 50, 0)
  s1 <- slr_app_sample(2026, 50, 1)
  s2 <- slr_app_sample(2026, 50, 2)
  expect_identical(s1$x, s0$x)
  expect_identical(s2$x, s0$x)
  expect_false(isTRUE(all.equal(s1$z, s0$z)))
  expect_identical(slr_app_sample(2026, 50, 1)$z, s1$z)   # reproducible
  # block structure: z of sample k is the (k + 1)-th block after x
  set.seed(2026); invisible(runif(50, 0, 10))
  zz <- rnorm(150)
  expect_identical(s0$z, zz[1:50])
  expect_identical(s1$z, zz[51:100])
  expect_identical(s2$z, zz[101:150])
})

test_that("app sample: same z, so sigma rescales and beta1 tilts the scatter", {
  smp <- slr_app_sample(1, 30, 0)
  y1 <- slr_app_y(smp, 2, 1, 1)
  y3 <- slr_app_y(smp, 2, 1, 3)
  expect_equal(y3 - (2 + smp$x), 3 * (y1 - (2 + smp$x)))
  fa <- slr_fit(smp$x, slr_app_y(smp, 2, 1, 2))
  fb <- slr_fit(smp$x, slr_app_y(smp, 2, -1, 2))
  expect_equal(fa$b1 - fb$b1, 2)          # slope shifts by the change in beta1
  expect_equal(fa$s, fb$s)                # residuals unchanged
})
