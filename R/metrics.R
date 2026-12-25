#' Scaled forecast errors
#'
#' `MASE()` is the mean absolute error and `RMSSE()` the root mean squared error,
#' each scaled by the in-sample error of the (seasonal) naive forecast on the
#' training data. `AMSE()` is the absolute value of the mean error with the scale
#' of `MASE()`; it measures bias, not accuracy.
#'
#' @param y Observed values in the evaluation period.
#' @param yhat Forecasts of `y`.
#' @param s Period of the naive forecast: 1, or the seasonal period.
#' @param train Training data, more than `s` observations.
#' @return A single number; `NaN` or `Inf` if the naive forecast is exact on the
#'   training data.
#' @examples
#' train <- c(1, 3, 2, 4)
#' MASE(c(5, 4), c(4, 4), train = train)
#' RMSSE(c(5, 4), c(4, 4), train = train)
#' AMSE(c(5, 4), c(4, 4), train = train)
#' @name scaled_errors
NULL

#' @rdname scaled_errors
#' @export
MASE <- function(y, yhat, s = 1, train) {
  d <- naive_errors(y, yhat, s, train)
  mean(abs(y - yhat)) / mean(abs(d))
}

#' @rdname scaled_errors
#' @export
RMSSE <- function(y, yhat, s = 1, train) {
  d <- naive_errors(y, yhat, s, train)
  sqrt(mean((y - yhat)^2) / mean(d^2))
}

#' @rdname scaled_errors
#' @export
AMSE <- function(y, yhat, s = 1, train) {
  d <- naive_errors(y, yhat, s, train)
  abs(mean(y - yhat)) / mean(abs(d))
}

naive_errors <- function(y, yhat, s, train) {
  if (missing(train)) {
    stop("`train` is required: errors are scaled by the training data.", call. = FALSE)
  }
  if (length(y) != length(yhat)) stop("`y` and `yhat` differ in length.", call. = FALSE)
  if (length(train) <= s) stop("`train` must have more than `s` values.", call. = FALSE)
  diff(as.numeric(train), lag = s)
}

#' Accuracy of detected changepoints
#'
#' Detected and true changepoints are matched one to one, so several detections
#' near one true changepoint count as one success.
#'
#' @param detected,true Integer vectors of changepoints.
#' @param n Length of the series.
#' @param tol Largest distance for a match.
#' @return Named vector with the number of detected changepoints, `precision`
#'   (1 if nothing is detected), `recall` (1 if there is nothing to detect),
#'   `f1`, and the `hausdorff` distance (`n` if exactly one set is empty).
#' @examples
#' cp_accuracy(c(48, 50, 80), true = c(50, 120), n = 200)
#' @export
cp_accuracy <- function(detected, true, n, tol = 5) {
  detected <- sort(unique(detected))
  true <- sort(unique(true))
  hits <- 0
  i <- j <- 1
  while (i <= length(detected) && j <= length(true)) {
    d <- detected[i] - true[j]
    if (abs(d) <= tol) {
      hits <- hits + 1
      i <- i + 1
      j <- j + 1
    } else if (d < 0) {
      i <- i + 1
    } else {
      j <- j + 1
    }
  }
  precision <- if (length(detected)) hits / length(detected) else 1
  recall <- if (length(true)) hits / length(true) else 1
  hausdorff <- if (length(detected) && length(true)) {
    gaps <- abs(outer(detected, true, "-"))
    max(apply(gaps, 1, min), apply(gaps, 2, min))
  } else if (length(detected) || length(true)) n else 0
  c(n_detected = length(detected), precision = precision, recall = recall,
    f1 = if (hits > 0) 2 * precision * recall / (precision + recall) else
      as.numeric(precision == 1 && recall == 1),
    hausdorff = hausdorff)
}
