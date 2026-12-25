#' Detect changepoints, forecast and reconcile
#'
#' Detects changepoints in every series, forecasts each from the observations
#' after its last changepoint, and makes the forecasts coherent.
#'
#' @param Y Numeric matrix with one column per series, ordered as the rows of
#'   the summing matrix (bottom series first). A warning is given if upper series
#'   are not the sums of the bottom series.
#' @param hierarchy Object from [new_hierarchy()].
#' @param h Forecast horizon.
#' @param strategy Detection strategy: `"independent"`; `"topdown"` or
#'   `"bottomup"`, see [detect_cp_topdown()]; `"coupled"`, see
#'   [detect_cp_coupled()]; or `"none"`, no changepoints, for comparison.
#' @param eta,inheritance,soft_inherit_window,align_cap Options of the
#'   hierarchical strategies; see [detect_cp_topdown()].
#' @param w Deprecated and ignored.
#' @param cost `"mean"`, `"gaussian"` or `"trend"`; see [segment_cost_mean()].
#' @param n_star,base_model Forecasting model; see `n_star` and `model` in
#'   [base_forecast_last_segment()]. Not used by `"structured"`.
#' @param reconciliation `"sum"` (bottom-up); `"ols"`, `"wls_struct"`,
#'   `"wls_var"` or `"mint"` (shrinkage), see [reconcile_forecasts()];
#'   `"structured"`, see [structured_fit()]; or `"none"` (base forecasts of all
#'   series, generally not coherent). `"wls_var"` and `"mint"` use only
#'   residuals after the last changepoint of each series. If that leaves fewer
#'   than 3, they use the deviations from the mean of each of its segments.
#' @param betas Penalty per changepoint: one value per series, or a function; see
#'   [detect_cp_independent()].
#' @param min_seg_len Minimum segment length; see [detect_cp_window()].
#' @param lambda,order Options of [structured_fit()].
#' @param period Observations per seasonal cycle, or `NULL` for none. An additive
#'   seasonal pattern is removed first, with [deseasonalise()], and added to the
#'   forecasts.
#' @return List with
#'   \item{taus}{changepoints of each series;}
#'   \item{base}{h x (number of series) matrix of base forecasts, `NA` for upper
#'     series if they are not used;}
#'   \item{ytilde}{matrix of final forecasts;}
#'   \item{models}{model used for each series, or `NA`;}
#'   \item{lambda}{weights used by `"structured"`, otherwise `NULL`.}
#' @examples
#' sim <- sim_hier_data(Tn = 100, seed = 1)
#' hier <- new_hierarchy(sim$S, sim$levels, colnames(sim$Y))
#' fit <- fit_forecast(sim$Y, hier, h = 3, base_model = "mean",
#'                     reconciliation = "mint")
#' fit$taus
#' fit$ytilde
#' @export
fit_forecast <- function(Y, hierarchy, h = 6,
                         strategy = c("independent", "topdown", "bottomup",
                                      "coupled", "none"),
                         eta = 1, w = NULL, soft_inherit_window = 5,
                         cost = c("mean", "gaussian", "trend"), n_star = 0,
                         reconciliation = c("sum", "ols", "wls_struct", "wls_var",
                                            "mint", "structured", "none"),
                         base_model = c("arima", "mean", "xgboost"),
                         betas = NULL, min_seg_len = NULL,
                         inheritance = c("none", "soft", "strict"),
                         align_cap = 5, lambda = NULL, order = 1, period = NULL) {
  strategy <- match.arg(strategy)
  cost <- match.arg(cost)
  reconciliation <- match.arg(reconciliation)
  base_model <- match.arg(base_model)
  inheritance <- match.arg(inheritance)
  h <- check_horizon(h)
  warn_window(w)
  Y <- check_Y(Y, hierarchy$nt)
  bottom <- seq_len(hierarchy$nb)
  if (!coherence_ok(Y, hierarchy$S, tol = 1e-6)) {
    warning("Upper series in `Y` are not the sums of the bottom series.", call. = FALSE)
  }

  if (!is.null(period)) {
    # Detect, forecast and reconcile the adjusted data, then restore the effects.
    s <- deseasonalise(Y, period, hierarchy, cost, betas, min_seg_len)
    args <- mget(setdiff(names(formals()), c("Y", "period", "w")))
    fit <- do.call(fit_forecast, c(list(Y = s$adjusted), args))
    future <- s$effects[(nrow(Y) + seq_len(h) - 1) %% period + 1, , drop = FALSE]
    fit$base <- fit$base + future
    fit$ytilde <- fit$ytilde + future
    return(fit)
  }

  detect <- function(Y) {
    if (strategy == "none") return(rep(list(integer(0)), ncol(Y)))
    if (strategy == "independent") {
      return(detect_cp_independent(Y, betas = betas, cost = cost, min_seg_len = min_seg_len))
    }
    if (strategy == "coupled") {
      return(detect_cp_coupled(Y, hierarchy, eta, cost = cost, min_seg_len = min_seg_len,
                               align_cap = align_cap, betas = betas))
    }
    detect_sequential(Y, hierarchy, eta, soft_inherit_window, cost, min_seg_len,
                      inheritance, align_cap, betas, direction = strategy)
  }
  taus <- detect(Y)
  names(taus) <- hierarchy$names
  base <- matrix(NA_real_, h, hierarchy$nt, dimnames = list(NULL, hierarchy$names))
  models <- rep(NA_character_, hierarchy$nt)

  if (reconciliation == "structured") {
    sr <- structured_fit(Y, hierarchy, h, lambda = lambda, order = order,
                         taus = taus, detect = detect)
    base[, bottom] <- sr$yhatB
    models[bottom] <- sprintf("ar(%d)", lengths(sr$coefficients) - 1L)
    return(list(taus = taus, base = base, ytilde = sr$ytilde, models = models,
                lambda = sr$lambda))
  }

  # Bottom-up reconciliation does not use upper-level base forecasts.
  series <- if (reconciliation == "sum") bottom else seq_len(hierarchy$nt)
  residuals <- matrix(NA_real_, nrow(Y), hierarchy$nt)
  for (j in series) {
    x <- last_segment(Y[, j], taus[[j]])
    fc <- base_forecast_last_segment(x, h = h, n_star = n_star, model = base_model)
    base[, j] <- fc
    models[j] <- attr(fc, "model")
    residuals[nrow(Y) - length(x) + seq_along(x), j] <- attr(fc, "residuals")
  }
  if (reconciliation %in% c("wls_var", "mint") && "xgboost" %in% models) {
    stop("Reconciliation \"", reconciliation, "\" needs residuals, which are not ",
         "available for XGBoost. Use \"ols\" or \"wls_struct\".", call. = FALSE)
  }

  if (reconciliation %in% c("wls_var", "mint")) {
    for (j in which(colSums(!is.na(residuals)) < 3)) {
      residuals[, j] <- segment_deviations(Y[, j], taus[[j]])
    }
  }

  ytilde <- switch(reconciliation,
    sum = reconcile(base[, bottom, drop = FALSE], hierarchy$S),
    none = base,
    mint = reconcile_forecasts(base, hierarchy$S, "mint_shrink", residuals),
    reconcile_forecasts(base, hierarchy$S, reconciliation, residuals)
  )
  attr(ytilde, "shrinkage") <- NULL
  colnames(ytilde) <- hierarchy$names
  list(taus = taus, base = base, ytilde = ytilde, models = models, lambda = NULL)
}

#' Rolling-origin evaluation
#'
#' Applies [fit_forecast()] to growing training periods and compares each
#' forecast with the following `h` observations. All steps, including changepoint
#' detection, use only the training period.
#'
#' @param Y,hierarchy,h See [fit_forecast()].
#' @param initial Length of the first training period.
#' @param step Number of observations between origins.
#' @param s Period of the naive forecast used for scaling; see [MASE()].
#' @param ... Further arguments of [fit_forecast()].
#' @return List with the `origins` (last training index), the `errors` (array:
#'   origin x horizon x series), and `accuracy`, a data frame with the scaled
#'   errors of each series. Errors are scaled by their own training period before
#'   averaging.
#' @examples
#' sim <- sim_hier_data(Tn = 80, seed = 1)
#' hier <- new_hierarchy(sim$S, sim$levels, colnames(sim$Y))
#' rolling_origin(sim$Y, hier, h = 2, initial = 60, step = 6,
#'                base_model = "mean")$accuracy
#' @export
rolling_origin <- function(Y, hierarchy, h = 1, initial = ceiling(nrow(Y) / 2),
                           step = h, s = 1, ...) {
  h <- check_horizon(h)
  Y <- check_Y(Y, hierarchy$nt)
  step <- check_horizon(step)
  initial <- check_horizon(initial)
  if (initial + h > nrow(Y)) stop("`initial` leaves no evaluation period.", call. = FALSE)
  if (initial <= s) stop("`initial` must be larger than `s`.", call. = FALSE)
  origins <- seq.int(initial, nrow(Y) - h, by = step)
  p <- hierarchy$nt
  errors <- array(NA_real_, c(length(origins), h, p),
                  dimnames = list(origins, seq_len(h), hierarchy$names))
  scaled <- squared <- errors
  for (k in seq_along(origins)) {
    past <- Y[seq_len(origins[k]), , drop = FALSE]
    fc <- fit_forecast(past, hierarchy, h = h, ...)$ytilde
    e <- Y[origins[k] + seq_len(h), , drop = FALSE] - fc
    d <- diff(past, lag = s)
    errors[k, , ] <- e
    scaled[k, , ] <- e / rep(colMeans(abs(d)), each = h)
    squared[k, , ] <- e^2 / rep(colMeans(d^2), each = h)
  }
  accuracy <- data.frame(
    series = hierarchy$names,
    MASE = apply(abs(scaled), 3, mean),
    RMSSE = sqrt(apply(squared, 3, mean)),
    AMSE = abs(apply(scaled, 3, mean)),
    row.names = NULL
  )
  list(origins = origins, errors = errors, accuracy = accuracy)
}
