#' Remove additive seasonality
#'
#' Estimates a fixed additive seasonal pattern and subtracts it. Apply it before
#' detecting changepoints: a seasonal pattern otherwise causes false ones.
#'
#' For each series, deviations from a centred moving average are first summarised
#' by their median in each season. Changepoints are then detected in the adjusted
#' series, and the seasonal effects estimated again by least squares together
#' with the level (or line, for `cost = "trend"`) of every segment. This is
#' repeated up to 3 times. Ordinary classical decomposition is not used, because
#' a large change distorts its seasonal effects, which then cause false
#' changepoints.
#'
#' With a `hierarchy`, effects are estimated for the bottom series and summed, so
#' that adjusted series and effects are coherent. Without one, every column is
#' treated separately.
#'
#' Use at least about 10 cycles. In simulations of monthly series without changes
#' and with default penalties, 25% gave a false changepoint at 4 years, 8% at 10
#' and 2% at 20, against 9%, 5% and 2% for data that had no seasonality. Patterns that change over time, or that grow with the
#' level, are not removed.
#'
#' @param Y Numeric vector, or matrix with one column per series.
#' @param period Number of observations per cycle, for example 12 for monthly
#'   data. At least two full cycles are needed.
#' @param hierarchy Optional object from [new_hierarchy()].
#' @param cost,betas,min_seg_len Used to detect changepoints; see
#'   [detect_cp_independent()].
#' @return List with `adjusted`, the data without the seasonal effects, and
#'   `effects`, a matrix (`period` x series) of effects that sum to 0. Row 1
#'   belongs to the first observation.
#' @seealso The `period` argument of [fit_forecast()].
#' @examples
#' set.seed(1)
#' x <- 10 * sin(2 * pi * (1:120) / 12) + rep(c(0, 5), each = 60) + rnorm(120)
#' detect_cp_window(deseasonalise(x, 12)$adjusted)
#' @export
deseasonalise <- function(Y, period, hierarchy = NULL,
                          cost = c("mean", "gaussian", "trend"), betas = NULL,
                          min_seg_len = NULL) {
  cost <- match.arg(cost)
  vector <- is.null(dim(Y))
  Y <- if (vector) matrix(check_series(Y, "Y")) else check_Y(Y, hierarchy$nt)
  check_period(period, nrow(Y))
  estimated <- if (is.null(hierarchy)) seq_len(ncol(Y)) else seq_len(hierarchy$nb)
  if (is.numeric(betas)) {
    if (length(betas) != ncol(Y)) {
      stop("`betas` must have one value per series.", call. = FALSE)
    }
    betas <- betas[estimated]
  }

  effects <- vapply(estimated, function(j) {
    seasonal_effects(Y[, j], period, function(x) {
      detect_cp_independent(matrix(x), cost = cost, min_seg_len = min_seg_len,
                            betas = if (is.numeric(betas)) betas[j] else betas)[[1]]
    }, trend = cost == "trend")
  }, numeric(period))
  if (!is.null(hierarchy)) effects <- effects %*% t(hierarchy$S)
  dimnames(effects) <- list(NULL, colnames(Y))
  adjusted <- Y - effects[rep_len(seq_len(period), nrow(Y)), , drop = FALSE]
  list(adjusted = if (vector) as.numeric(adjusted) else adjusted, effects = effects)
}

seasonal_effects <- function(x, period, detect, trend) {
  n <- length(x)
  season <- rep_len(seq_len(period), n)
  weights <- if (period %% 2 == 1) rep(1, period) else c(0.5, rep(1, period - 1), 0.5)
  detrended <- x - as.numeric(stats::filter(x, weights / period, sides = 2))
  effects <- as.numeric(tapply(detrended, season, stats::median, na.rm = TRUE))
  effects <- effects - mean(effects)
  tau <- NULL
  for (i in 1:3) {
    new <- detect(x - effects[season])
    # More changes than cycles: they cannot be separated from seasonality.
    if (identical(new, tau) || length(new) > n / period) break
    tau <- new
    fit <- joint_effects(x, season, period, tau, trend)
    if (is.null(fit)) break
    effects <- fit
  }
  effects
}

# Least squares estimates of seasonal effects, with a separate level (and slope)
# in each segment. NULL if they are not identified.
joint_effects <- function(x, season, period, tau, trend) {
  segment <- factor(findInterval(seq_along(x) - 1, tau))
  level <- outer(as.integer(segment), seq_len(nlevels(segment)), "==") + 0
  S <- rbind(diag(period - 1), -1)[season, , drop = FALSE] # effects sum to 0
  u <- seq_along(x) / length(x)
  X <- cbind(S, level, if (trend) level * u)
  fit <- qr(X)
  if (fit$rank < ncol(X)) return(NULL)
  b <- qr.coef(fit, x)[seq_len(period - 1)]
  c(b, -sum(b))
}

check_period <- function(period, n) {
  if (!is.numeric(period) || length(period) != 1L || !is.finite(period) ||
      period < 2 || period %% 1 != 0) {
    stop("`period` must be a single integer of at least 2.", call. = FALSE)
  }
  if (n < 2 * period) {
    stop("At least two full cycles are needed to estimate seasonality.", call. = FALSE)
  }
}
