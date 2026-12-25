#' Forecast from the last segment
#'
#' Uses GM(1,1) for short segments if requested through `n_star`, and `model`
#' otherwise.
#'
#' @param x Numeric vector: the observations after the last changepoint.
#' @param h Forecast horizon.
#' @param n_star GM(1,1) is used for positive segments of 4 to `n_star`
#'   observations. The default 0 never uses it.
#' @param model `"arima"`, `"mean"` (segment mean) or `"xgboost"`, which needs
#'   the suggested package 'xgboost' and at least 10 observations; shorter
#'   segments use ARIMA.
#' @return Numeric vector of `h` forecasts. Attribute `"model"` is the model used
#'   and `"residuals"` its in-sample residuals (`NA` where not available; always
#'   for XGBoost, whose in-sample errors are not representative).
#' @examples
#' base_forecast_last_segment(c(5, 6, 7, 8, 9), h = 2, n_star = 8)
#' @export
base_forecast_last_segment <- function(x, h, n_star = 0,
                                       model = c("arima", "mean", "xgboost")) {
  model <- match.arg(model)
  x <- check_series(x)
  h <- check_horizon(h)
  n <- length(x)
  if (n >= 4 && n <= n_star && all(x > 0)) {
    model <- "gm11"
  } else if (model == "xgboost" && n < 10) {
    model <- "arima"
  }
  if (model == "arima" && n < 3) model <- "mean"
  out <- switch(model,
    gm11 = {
      fit <- gm11_fit(x)
      list(forecast = gm11_forecast(fit, h),
           residuals = c(NA, x[-1] - gm11_forecast(fit, n - 1, n_obs = 1)))
    },
    mean = list(forecast = rep(mean(x), h), residuals = x - mean(x)),
    xgboost = list(forecast = xgboost_forecast(x, h), residuals = rep(NA_real_, n)),
    arima = arima_model(x, h)
  )
  structure(out$forecast, model = model, residuals = out$residuals)
}
