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

test_that("residuals line up with the data", {
  x <- c(5, 6, 7.5, 8, 9.2)
  r <- function(...) attr(base_forecast_last_segment(...), "residuals")
  fit <- gm11_fit(x)
  k <- 1:5
  fitted <- c(NA, diff((x[1] - fit$b / fit$a) * exp(-fit$a * (k - 1))))
  expect_equal(r(x, 1, n_star = 8), x - fitted)
  expect_equal(r(x, 1, model = "mean"), x - mean(x))
  set.seed(1)
  y <- as.numeric(arima.sim(list(ar = 0.8), 80))
  fc <- base_forecast_last_segment(y, 2)
  ref <- forecast::auto.arima(y, stepwise = FALSE, approximation = TRUE)
  expect_equal(attr(fc, "residuals"), as.numeric(residuals(ref)))
})

test_that("arima_lastseg_forecast matches forecast and handles short segments", {
  set.seed(1)
  y <- as.numeric(arima.sim(list(ar = 0.8), 80))
  fit <- forecast::auto.arima(y, stepwise = FALSE, approximation = TRUE)
  expect_equal(arima_lastseg_forecast(y, 3), as.numeric(forecast::forecast(fit, h = 3)$mean))
  expect_equal(arima_lastseg_forecast(c(1, 3), 2), c(2, 2))
})
