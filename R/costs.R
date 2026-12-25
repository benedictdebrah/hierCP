#' Segment costs
#'
#' Cost of fitting one segment `x[a:b]`. `segment_cost_mean()` is the residual
#' sum of squares about the segment mean. `segment_cost_gaussian()` is
#' `n * log(v)`, where `v` is the maximum likelihood variance (divisor `n`), for
#' changes in mean and variance. `segment_cost_trend()` is the residual sum of
#' squares about a straight line fitted to the segment, for changes in level and
#' slope; lines of neighbouring segments need not meet. The `_fast` versions take cumulative sums of
#' `x` and `x^2`; centre `x` first, because precision is lost when its mean is
#' large relative to its spread.
#'
#' @param x Numeric vector.
#' @param a,b First and last index of the segment.
#' @param cum_x,cum_x2 Cumulative sums of `x` and of `x^2`.
#' @return A single number.
#' @examples
#' x <- c(1, 2, 4, 8)
#' segment_cost_mean(x, 1, 4)
#' segment_cost_mean_fast(cumsum(x), cumsum(x^2), 1, 4)
#' @name segment_cost
NULL

#' @rdname segment_cost
#' @export
segment_cost_mean <- function(x, a, b) {
  seg <- x[a:b]
  sum((seg - mean(seg))^2)
}

#' @rdname segment_cost
#' @export
segment_cost_gaussian <- function(x, a, b) {
  n <- b - a + 1
  n * log(segment_cost_mean(x, a, b) / n + 1e-12)
}

#' @rdname segment_cost
#' @export
segment_cost_trend <- function(x, a, b) {
  t <- (a:b) - (a + b) / 2
  seg <- x[a:b] - mean(x[a:b])
  if (a == b) return(0)
  sum((seg - t * sum(t * seg) / sum(t^2))^2)
}

#' @rdname segment_cost
#' @export
segment_cost_mean_fast <- function(cum_x, cum_x2, a, b) {
  n <- b - a + 1
  sum_x <- cum_x[b] - if (a > 1) cum_x[a - 1] else 0
  sum_x2 <- cum_x2[b] - if (a > 1) cum_x2[a - 1] else 0
  max(0, sum_x2 - sum_x^2 / n)
}

#' @rdname segment_cost
#' @export
segment_cost_gaussian_fast <- function(cum_x, cum_x2, a, b) {
  n <- b - a + 1
  n * log(segment_cost_mean_fast(cum_x, cum_x2, a, b) / n + 1e-12)
}

#' Misalignment between two sets of changepoints
#'
#' Sum, over the changepoints in `tau_j`, of the distance to the nearest
#' changepoint in `tau_i`. The measure is not symmetric.
#'
#' @param tau_i,tau_j Integer vectors of changepoints.
#' @return A non-negative number; 0 if either set is empty.
#' @examples
#' misalignment_R(c(40, 100), c(42, 95))
#' @export
misalignment_R <- function(tau_i, tau_j) {
  if (length(tau_i) == 0 || length(tau_j) == 0) return(0)
  sum(vapply(tau_j, function(tj) min(abs(tau_i - tj)), numeric(1)))
}
