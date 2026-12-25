#' Noise variance and default changepoint penalty
#'
#' `noise_variance()` estimates the variance of independent noise from first
#' differences, using the median absolute deviation, so that a few mean shifts
#' have little influence. `cp_penalty()` returns `multiplier * v * log(n)`, where
#' `v` is this variance for `cost = "mean"` and 1 for `cost = "gaussian"`, whose
#' cost does not depend on units.
#'
#' The default multipliers (2.5 and 3) were chosen by simulation with
#' independent Gaussian noise. The proportion of series without changes that
#' gave a false changepoint (1000 replicates; Gaussian cost with segments of at
#' least 5) was:
#'
#' | n | mean cost | Gaussian cost |
#' |---|---|---|
#' | 50 | 0.10 | 0.09 |
#' | 100 | 0.06 | 0.04 |
#' | 200 | 0.03 | 0.03 |
#' | 500 | 0.01 | 0.01 |
#'
#' **Positive autocorrelation invalidates these rates.** With first-order
#' autocorrelation 0.3 the mean cost gave false changepoints in about half of
#' such series, and with 0.6 in over 90%. Use a larger multiplier for such data.
#'
#' @param x Numeric vector.
#' @param cost `"mean"` or `"gaussian"`.
#' @param multiplier Positive number; default 2.5 for the mean cost and 3 for the
#'   Gaussian cost.
#' @return A single number.
#' @examples
#' set.seed(1)
#' x <- rnorm(100, sd = 3) + rep(c(0, 20), each = 50)
#' noise_variance(x)
#' cp_penalty(x)
#' @export
cp_penalty <- function(x, cost = c("mean", "gaussian"), multiplier = NULL) {
  cost <- match.arg(cost)
  x <- check_series(x)
  if (is.null(multiplier)) multiplier <- if (cost == "mean") 2.5 else 3
  if (!is.numeric(multiplier) || length(multiplier) != 1L ||
      !is.finite(multiplier) || multiplier <= 0) {
    stop("`multiplier` must be a single positive number.", call. = FALSE)
  }
  multiplier * log(length(x)) * if (cost == "mean") noise_variance(x) else 1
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
