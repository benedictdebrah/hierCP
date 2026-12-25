#' Detect changepoints independently in each series
#'
#' Applies [detect_cp_window()] to every column. No information is shared.
#'
#' @param Y Numeric matrix with one column per series.
#' @param levels Unused; kept for compatibility.
#' @param betas Penalty per changepoint, one value per series. The default
#'   `log(nrow(Y))` assumes unit noise variance and gives frequent false
#'   positives; see [detect_cp_window()].
#' @param w Deprecated and ignored.
#' @param cost `"mean"` or `"gaussian"` (mean and variance).
#' @param min_seg_len Minimum segment length; see [detect_cp_window()].
#' @return List with one integer vector of changepoints per series.
#' @examples
#' set.seed(1)
#' Y <- cbind(c(rnorm(40), rnorm(40, 5)), rnorm(80))
#' detect_cp_independent(Y, betas = rep(2 * log(80), 2))
#' @export
detect_cp_independent <- function(Y, levels = NULL, betas = NULL, w = NULL,
                                  cost = c("mean", "gaussian"),
                                  min_seg_len = NULL) {
  cost <- match.arg(cost)
  warn_window(w)
  Y <- check_Y(Y)
  p <- ncol(Y)
  if (is.null(betas)) betas <- rep(log(nrow(Y)), p)
  if (length(betas) != p) stop("`betas` must have one value per series.", call. = FALSE)
  lapply(seq_len(p), function(j) {
    detect_cp_window(Y[, j], beta = betas[j], cost_fun = cost_function(cost),
                     min_seg_len = min_seg_len)
  })
}
