# ols-simple.R — least-squares estimates for simple linear regression.
# PROVISIONAL (pipeline test); revised when Lesson 1 is written.

ols_simple <- function(x, y) {
  stopifnot(is.numeric(x), is.numeric(y), length(x) == length(y), length(x) >= 2)
  sxx <- sum((x - mean(x))^2)
  if (sxx == 0) stop("x has zero variance; the slope is not identifiable.")
  b1 <- sum((x - mean(x)) * (y - mean(y))) / sxx
  b0 <- mean(y) - b1 * mean(x)
  c(intercept = b0, slope = b1)
}
