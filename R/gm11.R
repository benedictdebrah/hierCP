#' GM(1,1) grey model
#'
#' `gm11_fit()` estimates `a` and `b` in `x(k) = -a z(k) + b` by least squares,
#' where `z(k)` is the mean of consecutive cumulative sums. `gm11_forecast()`
#' returns `(x(1) - b/a) (1 - exp(a)) exp(-a (k - 1))` for `k = n + 1, ..., n + h`,
#' evaluated in a form that remains stable as `a` approaches 0.
#'
#' The model assumes positive data with roughly exponential growth or decay. It
#' can extrapolate wildly otherwise, so non-positive data give a warning.
#'
#' @param x Numeric vector of length 4 or more.
#' @param fit Result of `gm11_fit()`.
#' @param h Forecast horizon.
#' @param n_obs Number of observations used in the fit.
#' @return `gm11_fit()` returns a list with `a`, `b`, the first observation
#'   `x1_1` and the length `n`. `gm11_forecast()` returns `h` forecasts.
#' @references Deng, J.-L. (1982). Control problems of grey systems. *Systems &
#'   Control Letters*, 1(5), 288-294. \doi{10.1016/S0167-6911(82)80025-X}
#' @examples
#' fit <- gm11_fit(100 * 1.1^(0:7))
#' gm11_forecast(fit, h = 3)
#' @name gm11
NULL

#' @rdname gm11
#' @export
gm11_fit <- function(x) {
  x <- check_series(x)
  n <- length(x)
  if (n < 4) stop("GM(1,1) needs at least 4 observations.", call. = FALSE)
  if (any(x <= 0)) {
    warning("GM(1,1) assumes positive data; forecasts may be unreliable.",
            call. = FALSE)
  }
  X1 <- cumsum(x)
  Z1 <- (X1[-1] + X1[-n]) / 2
  theta <- qr.coef(qr(cbind(1, -Z1)), x[-1])
  if (anyNA(theta)) theta <- c(mean(x[-1]), 0) # Z1 is constant: no growth term
  list(a = theta[[2]], b = theta[[1]], x1_1 = x[1], n = n)
}

#' @rdname gm11
#' @export
gm11_forecast <- function(fit, h, n_obs = fit$n) {
  h <- check_horizon(h)
  a <- fit$a
  growth <- if (a == 0) 1 else expm1(a) / a
  (fit$b - a * fit$x1_1) * growth * exp(-a * (n_obs + seq_len(h) - 1))
}
