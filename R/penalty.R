#' Noise variance and default changepoint penalty
#'
#' `noise_variance()` estimates the variance of independent noise from first
#' differences, using the median absolute deviation, so that a few mean shifts
#' have little influence. `cp_penalty()` returns `multiplier * v * log(n)`, where
#' `v` is this variance, or 1 for `cost = "gaussian"`, whose cost does not depend
#' on units.
#'
#' The default multipliers (2.5, 3 and 3) were chosen by simulation with
#' independent Gaussian noise. The proportion of series without changes that
#' gave a false changepoint (1000 replicates; Gaussian and trend costs with
#' segments of at least 5) was:
#'
#' | n | mean cost | Gaussian cost | trend cost |
#' |---|---|---|---|
#' | 50 | 0.10 | 0.09 | 0.11 |
#' | 100 | 0.06 | 0.04 | 0.06 |
#' | 200 | 0.03 | 0.03 | 0.04 |
#' | 500 | 0.01 | 0.01 | 0.01 |
#'
#' **Positive autocorrelation invalidates these rates.** With first-order
#' autocorrelation 0.3 the mean cost gave false changepoints in about half of
#' such series, and with 0.6 in over 90%.
#'
#' With `autocorrelation = TRUE` the penalty is multiplied by
#' `(1 + phi) / (1 - phi)`, the ratio of long-run to marginal variance of a
#' first-order autoregression. `noise_ar1()` estimates `phi`, between 0 and
#' 0.95, by comparing squared differences at lags 1 and 2 after removing the
#' largest, so that mean shifts have little influence. In the same simulations
#' false-positive rates were then 0.07 (`n = 50`), 0.03 (200) and 0.02 (500) for
#' `phi = 0.3`, and 0.11, 0.05 and 0.02 for `phi = 0.6`.
#'
#' The price is lower power. A jump of 1.5 marginal standard deviations was found
#' in 95% of series of length 200 with `phi = 0.3`, 65% with 0.6 and 34% with
#' 0.8, and less often in shorter series. For seasonal data
#' see [deseasonalise()], and for trends use `cost = "trend"`.
#'
#' @param x Numeric vector.
#' @param cost `"mean"`, `"gaussian"` or `"trend"`; see [segment_cost_mean()].
#' @param multiplier Positive number; default 2.5 for the mean cost and 3 for the
#'   others.
#' @param autocorrelation Allow for first-order autocorrelation?
#' @return A single number.
#' @examples
#' set.seed(1)
#' x <- rnorm(100, sd = 3) + rep(c(0, 20), each = 50)
#' noise_variance(x)
#' cp_penalty(x)
#' @export
cp_penalty <- function(x, cost = c("mean", "gaussian", "trend"), multiplier = NULL,
                       autocorrelation = FALSE) {
  cost <- match.arg(cost)
  x <- check_series(x)
  if (is.null(multiplier)) multiplier <- switch(cost, mean = 2.5, gaussian = 3, trend = 3)
  if (!is.numeric(multiplier) || length(multiplier) != 1L ||
      !is.finite(multiplier) || multiplier <= 0) {
    stop("`multiplier` must be a single positive number.", call. = FALSE)
  }
  phi <- if (autocorrelation) noise_ar1(x) else 0
  v <- if (cost == "gaussian") 1 else if (phi > 0) trimmed_variogram(x, 1) / (1 - phi) else noise_variance(x)
  multiplier * log(length(x)) * v * (1 + phi) / (1 - phi)
}

#' @rdname cp_penalty
#' @export
noise_ar1 <- function(x) {
  x <- check_series(x)
  if (length(x) < 4) return(0)
  v <- c(trimmed_variogram(x, 1), trimmed_variogram(x, 2))
  if (v[1] == 0) return(0)
  min(max(v[2] / v[1] - 1, 0), 0.95)
}

# Half the mean squared difference at a lag, without the largest differences,
# which are probably mean shifts.
trimmed_variogram <- function(x, lag) {
  d <- diff(x, lag = lag)
  d <- abs(d - stats::median(d)) # the median is the contribution of a trend
  m <- stats::mad(d, center = 0)
  if (m > 0) d <- d[d <= 5 * m]
  mean(d^2) / 2
}

#' @rdname cp_penalty
#' @export
noise_variance <- function(x) {
  x <- check_series(x)
  d <- diff(x)
  v <- if (length(d)) (stats::mad(d) / sqrt(2))^2 else 0
  # Over half the differences are identical, e.g. counts or rounded data.
  if (v == 0 && length(d) > 1) v <- stats::var(d) / 2
  max(v, (1e-10 * max(abs(x)))^2) # keep above rounding error
}
