#' Non-seasonal ARIMA forecast of a segment
#'
#' Selects a model with [forecast::auto.arima()]. Segments shorter than 3
#' observations are forecast by their mean.
#'
#' @param x Numeric vector.
#' @param h Forecast horizon.
#' @param n_star Unused; kept for compatibility.
#' @return Numeric vector of `h` forecasts.
#' @examples
#' set.seed(1)
#' arima_lastseg_forecast(rnorm(30, 10), h = 3)
#' @export
arima_lastseg_forecast <- function(x, h, n_star = NULL) {
  x <- check_series(x)
  h <- check_horizon(h)
  if (length(x) < 3) return(rep(mean(x), h))
  arima_model(x, h)$forecast
}

arima_model <- function(x, h) {
  fit <- forecast::auto.arima(x, stepwise = FALSE, approximation = TRUE)
  list(forecast = as.numeric(forecast::forecast(fit, h = h)$mean),
       residuals = as.numeric(stats::residuals(fit)))
}
