#' Ensure column names of a matrix or data frame
#' @param x Matrix or data frame.
#' @param names Character vector of column names.
#' @return `x` with the given column names.
#' @examples
#' ensure_colnames(matrix(1:4, 2), c("a", "b"))
#' @export
ensure_colnames <- function(x, names) {
  colnames(x) <- names
  x
}

#' Check that forecasts are coherent
#' @param ytilde Matrix of forecasts, one row per horizon and one column per
#'   series, bottom series first.
#' @param S Summing matrix.
#' @return `TRUE` if every series equals the sum of its bottom series, within an
#'   absolute tolerance of 1e-6.
#' @examples
#' S <- rbind(diag(2), 1)
#' coherence_ok(rbind(c(1, 2, 3)), S)
#' @export
coherence_ok <- function(ytilde, S) {
  y_sum <- S %*% t(ytilde[, seq_len(ncol(S)), drop = FALSE])
  all(abs(y_sum - t(ytilde)) < 1e-6)
}

#' Reconcile forecasts
#'
#' `reconcile()` is the bottom-up method: it sums bottom-level forecasts.
#' `reconcile_ols()` projects base forecasts of *all* series onto the coherent
#' subspace by ordinary least squares, `S (S'S)^{-1} S' yhat`.
#'
#' @param yhatB Matrix (horizon x bottom series) of bottom-level forecasts.
#' @param yhat Matrix (horizon x all series) of base forecasts, in the order of
#'   the rows of `S`.
#' @param S Summing matrix, bottom series first.
#' @return Matrix (horizon x all series) of coherent forecasts.
#' @references Hyndman, R. J., Ahmed, R. A., Athanasopoulos, G. and Shang, H. L.
#'   (2011). Optimal combination forecasts for hierarchical time series.
#'   *Computational Statistics & Data Analysis*, 55(9), 2579-2589.
#' @examples
#' S <- rbind(diag(3), 1)
#' reconcile(rbind(c(1, 2, 3)), S)
#' reconcile_ols(rbind(c(1, 2, 3, 10)), S)
#' @name reconcile
NULL

#' @rdname reconcile
#' @export
reconcile <- function(yhatB, S) {
  yhatB <- as.matrix(yhatB)
  if (ncol(yhatB) != ncol(S)) {
    stop("`yhatB` must have one column per bottom series.", call. = FALSE)
  }
  yhatB %*% t(S)
}

#' @rdname reconcile
#' @export
reconcile_ols <- function(yhat, S) {
  yhat <- as.matrix(yhat)
  if (ncol(yhat) != nrow(S)) {
    stop("`yhat` must have one column for every series (all rows of `S`), ",
         "not only the bottom series. Use reconcile() for bottom-up forecasts.",
         call. = FALSE)
  }
  t(qr.fitted(qr(S), t(yhat)))
}

#' Shrink bottom-level forecasts
#'
#' Returns `argmin_b wB ||b - yhatB||^2 + wU b' H' diag(lambda) H b` for each
#' horizon, where `H` holds the upper rows of the summing matrix, `wB` is the
#' bottom weight and `wU` the sum of the middle and top weights.
#'
#' This objective is **under revision**. It shrinks upper-level forecasts towards
#' zero, not towards data. The original tuning criterion is minimised by
#' `lambda = 0` for any data, so `tune = TRUE` returns the forecasts unchanged.
#'
#' @param Y Numeric matrix, bottom series in the first columns.
#' @param hierarchy Object from [new_hierarchy()].
#' @param h Forecast horizon.
#' @param weights Named vector with elements `bottom`, `mid` and `top`.
#' @param lambda Non-negative penalties, one per upper series; default 1. Used
#'   only if `tune = FALSE`.
#' @param tune If `TRUE`, use the minimiser of the original criterion
#'   (`lambda = 0`).
#' @param yhatB Matrix (h x bottom series) of base forecasts. If `NULL`, they
#'   are computed from the last 24 observations of each series.
#' @return List with `yhatB`, the adjusted `yhatB_star`, and `lambda`.
#' @examples
#' hier <- new_hierarchy(rbind(diag(2), 1), c(1, 1, 0))
#' structured_fit(hierarchy = hier, h = 1, yhatB = rbind(c(4, 6)),
#'                lambda = 0.5, tune = FALSE)
#' @export
structured_fit <- function(Y = NULL, hierarchy, h,
                           weights = c(bottom = 0.6, mid = 0.2, top = 0.2),
                           lambda = NULL, tune = TRUE, yhatB = NULL) {
  h <- check_horizon(h)
  nb <- hierarchy$nb
  H <- H_from_S(hierarchy$S)

  if (is.null(yhatB)) {
    Y <- check_Y(Y)
    yhatB <- vapply(seq_len(nb), function(i) {
      as.numeric(base_forecast_last_segment(utils::tail(Y[, i], 24), h))
    }, numeric(h))
    yhatB <- matrix(yhatB, nrow = h)
  }
  if (!is.matrix(yhatB) || !identical(dim(yhatB), c(h, nb))) {
    stop("`yhatB` must be a matrix with `h` rows and one column per bottom series.",
         call. = FALSE)
  }

  if (tune) {
    lambda <- numeric(nrow(H))
  } else if (is.null(lambda)) {
    lambda <- rep(1, nrow(H))
  }
  if (length(lambda) != nrow(H) || anyNA(lambda) || any(lambda < 0)) {
    stop("`lambda` must have one non-negative value per upper series.", call. = FALSE)
  }

  if (all(lambda == 0)) return(list(yhatB = yhatB, yhatB_star = yhatB, lambda = lambda))
  wB <- weights[["bottom"]]
  wU <- weights[["mid"]] + weights[["top"]]
  M <- wB * diag(nb) + wU * crossprod(H, lambda * H)
  list(yhatB = yhatB, yhatB_star = t(solve(M, wB * t(yhatB))), lambda = lambda)
}
