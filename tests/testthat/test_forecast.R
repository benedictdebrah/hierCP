test_that("XGBoost reproduces a periodic series", {
  skip_if_not_installed("xgboost")
  p <- c(0, 0, 0, 0, 10, 3, 7)
  expect_equal(xgboost_forecast(rep(p, 30), 7, lags = 1:7), p, tolerance = 0.05)
  # Non-contiguous, unordered lags: only lag 7 is informative on its own.
  expect_equal(xgboost_forecast(rep(p, 30), 14, lags = c(7, 2)), rep(p, 2), tolerance = 0.05)
  expect_error(xgboost_forecast(1:5, 2), "too short")
  expect_error(xgboost_forecast(1:50, 2, lags = 0:2), "lags")
})

test_that("the base model follows the documented rules", {
  model <- function(...) attr(base_forecast_last_segment(...), "model")
  x <- c(5, 6, 7, 8, 9)
  expect_identical(model(x, 2), "arima")
  expect_identical(model(x, 2, n_star = 8), "gm11")
  expect_identical(model(x, 2, n_star = 4), "arima")
  expect_identical(model(x - 6, 2, n_star = 8), "arima")
  expect_identical(model(c(3, 4), 2), "mean")
  expect_identical(model(x, 2, model = "xgboost"), "arima")
  expect_equal(as.numeric(base_forecast_last_segment(c(3, 5), 2, model = "mean")), c(4, 4))
})

test_that("last_segment starts after the last changepoint", {
  expect_identical(last_segment(1:10, c(3, 7)), 8:10)
  expect_identical(last_segment(1:10, integer(0)), 1:10)
  expect_error(last_segment(1:10, 10), "before the end")
})
