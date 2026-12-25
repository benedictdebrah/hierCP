# Direct evaluation of the time-response function, differenced.
gm11_direct <- function(fit, h) {
  k <- (fit$n - 1):(fit$n + h - 1)
  diff((fit$x1_1 - fit$b / fit$a) * exp(-fit$a * k) + fit$b / fit$a)
}

test_that("forecasts match the time-response function", {
  for (x in list(c(5, 6, 7, 8, 9), 100 * 1.1^(0:7), c(9, 7, 6, 4.5, 4))) {
    fit <- gm11_fit(x)
    expect_equal(gm11_forecast(fit, 4), gm11_direct(fit, 4))
  }
  expect_equal(gm11_forecast(gm11_fit(c(5, 6, 7, 8, 9)), 1, n_obs = 5), 10.32281, tolerance = 1e-6)
})

test_that("parameters solve the least squares problem", {
  x <- c(5, 6, 7, 8, 9)
  z <- (cumsum(x)[-1] + cumsum(x)[-5]) / 2
  fit <- gm11_fit(x)
  expect_equal(c(fit$b, -fit$a), unname(coef(lm(x[-1] ~ z))))
})

test_that("constant and near-constant series are stable", {
  expect_equal(gm11_forecast(gm11_fit(rep(5, 6)), 3), rep(5, 3))
  expect_equal(gm11_forecast(gm11_fit(5 + c(0, 1, -1, 1, 0) * 1e-9), 3), rep(5, 3), tolerance = 1e-6)
  expect_equal(suppressWarnings(gm11_forecast(gm11_fit(rep(0, 6)), 2)), c(0, 0))
})

test_that("unsuitable data are flagged", {
  expect_warning(gm11_fit(c(1, -1, 2, 3)), "positive")
  expect_error(gm11_fit(1:3), "at least 4")
})
