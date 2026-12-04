test_that("ols_simple() agrees with lm()", {
  set.seed(1)
  x <- rnorm(30)
  y <- 1 + 2 * x + rnorm(30)
  expect_equal(unname(ols_simple(x, y)), unname(coef(lm(y ~ x))))
})

test_that("ols_simple() reproduces the cars fit", {
  expect_equal(unname(ols_simple(cars$speed, cars$dist)),
               c(-17.579095, 3.932409), tolerance = 1e-6)
})

test_that("ols_simple() refuses constant x", {
  expect_error(ols_simple(rep(1, 5), 1:5), "zero variance")
})
