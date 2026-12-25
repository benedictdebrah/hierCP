#' Detect changepoints independently in each series
#'
#' Applies [detect_cp_window()] to every column. No information is shared.
#'
#' @param Y Numeric matrix with one column per series.
#' @param levels Unused; kept for compatibility.
#' @param betas Penalty per changepoint: one value per series, or a function that
#'   computes it from a series. Default [cp_penalty()]. For autocorrelated data
#'   use `function(x) cp_penalty(x, autocorrelation = TRUE)`.
#' @param w Deprecated and ignored.
#' @param cost `"mean"`, `"gaussian"` (mean and variance) or `"trend"` (level and
#'   slope); see [segment_cost_mean()].
#' @param min_seg_len Minimum segment length; see [detect_cp_window()].
#' @return List with one integer vector of changepoints per series.
#' @examples
#' set.seed(1)
#' Y <- cbind(c(rnorm(40), rnorm(40, 5)), rnorm(80))
#' detect_cp_independent(Y)
#' @export
detect_cp_independent <- function(Y, levels = NULL, betas = NULL, w = NULL,
                                  cost = c("mean", "gaussian", "trend"),
                                  min_seg_len = NULL) {
  cost <- match.arg(cost)
  warn_window(w)
  Y <- check_Y(Y)
  p <- ncol(Y)
  betas <- series_penalties(Y, betas, cost)
  lapply(seq_len(p), function(j) {
    detect_cp_window(Y[, j], beta = betas[j], cost_fun = cost_function(cost),
                     min_seg_len = min_seg_len)
  })
}

series_penalties <- function(Y, betas, cost) {
  if (is.null(betas)) {
    return(vapply(seq_len(ncol(Y)), function(j) cp_penalty(Y[, j], cost), numeric(1)))
  }
  if (is.function(betas)) {
    betas <- vapply(seq_len(ncol(Y)), function(j) as.numeric(betas(Y[, j])), numeric(1))
  }
  if (length(betas) != ncol(Y)) {
    stop("`betas` must have one value per series.", call. = FALSE)
  }
  betas
}
