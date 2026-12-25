#' Mean Absolute Scaled Error
#'
#' The scale is currently computed from `y` itself, whereas the standard
#' definition uses the training data. Values are therefore not comparable with
#' published ones.
#'
#' @param y Observed values, more than `s` of them.
#' @param yhat Forecasts of `y`.
#' @param s Seasonal period of the naive forecast used for scaling.
#' @return A single number.
#' @examples
#' MASE(c(1, 3, 2, 4), c(1, 2, 2, 3))
#' @export
MASE <- function(y, yhat, s = 1) {
  n <- length(y)
  scale <- mean(abs(y[(s+1):n] - y[1:(n-s)]))
  mean(abs(y - yhat)) / (scale + 1e-12)
}

#' Root Mean Squared Scaled Error
#'
#' The scale is currently computed from `y` itself, whereas the standard
#' definition uses the training data. Values are therefore not comparable with
#' published ones.
#'
#' @param y Observed values, more than `s` of them.
#' @param yhat Forecasts of `y`.
#' @param s Seasonal period of the naive forecast used for scaling.
#' @return A single number.
#' @examples
#' RMSSE(c(1, 3, 2, 4), c(1, 2, 2, 3))
#' @export
RMSSE <- function(y, yhat, s = 1) {
  n <- length(y)
  scale <- mean((y[(s+1):n] - y[1:(n-s)])^2)
  sqrt(mean((y - yhat)^2) / (scale + 1e-12))
}

#' Absolute Mean Scaled Error
#'
#' The scale is currently computed from `y` itself, whereas the standard
#' definition uses the training data. Values are therefore not comparable with
#' published ones.
#'
#' @param y Observed values, more than `s` of them.
#' @param yhat Forecasts of `y`.
#' @param s Seasonal period of the naive forecast used for scaling.
#' @return A single number.
#' @examples
#' AMSE(c(1, 3, 2, 4), c(1, 2, 2, 3))
#' @export
AMSE <- function(y, yhat, s = 1) {
  n <- length(y)
  scale <- mean(abs(y[(s+1):n] - y[1:(n-s)]))
  abs(mean(y - yhat)) / (scale + 1e-12)
}
