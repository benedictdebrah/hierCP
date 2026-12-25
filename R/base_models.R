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
#' @return Numeric vector of `h` forecasts, with the model used in attribute
#'   `"model"`.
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
  fc <- switch(model,
    gm11 = gm11_forecast(gm11_fit(x), h),
    mean = rep(mean(x), h),
    xgboost = xgboost_forecast(x, h),
    arima = arima_lastseg_forecast(x, h)
  )
  structure(fc, model = model)
}
