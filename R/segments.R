#' Observations after the last changepoint
#' @param x Numeric vector.
#' @param tau Changepoints (last index of each segment).
#' @return The part of `x` after the largest changepoint.
#' @examples
#' last_segment(1:10, c(3, 7))
#' @export
last_segment <- function(x, tau) {
  if (length(tau) == 0) return(x)
  if (max(tau) >= length(x)) {
    stop("Changepoints must be before the end of the series.", call. = FALSE)
  }
  x[(max(tau) + 1):length(x)]
}

# Deviations of a series from the mean of each of its segments.
segment_deviations <- function(x, tau) {
  x - stats::ave(x, findInterval(seq_along(x) - 1, tau))
}
