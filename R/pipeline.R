#' Detect changepoints, forecast and reconcile
#'
#' Detects changepoints in every series, forecasts each from the observations
#' after its last changepoint, and combines the forecasts.
#'
#' @param Y Numeric matrix with one column per series, ordered as the rows of
#'   the summing matrix (bottom series first).
#' @param hierarchy Object from [new_hierarchy()].
#' @param h Forecast horizon.
#' @param strategy Detection strategy: `"topdown"`, `"bottomup"` or
#'   `"independent"`. The first two are experimental; see [detect_cp_topdown()].
#' @param eta Misalignment weight for the hierarchical strategies.
#' @param w Deprecated and ignored.
#' @param soft_inherit_window Filter window for the hierarchical strategies.
#' @param cost `"mean"` or `"gaussian"`.
#' @param n_star,base_model Forecasting model; see `n_star` and `model` in
#'   [base_forecast_last_segment()].
#' @param weights,tune_lambda Passed to [structured_fit()]. With the default
#'   `tune_lambda = TRUE` forecasts are not shrunk.
#' @param reconciliation `"sum"` (bottom-up), `"ols"`, or `"none"` (base
#'   forecasts of all series, generally not coherent).
#' @param betas Penalties for `strategy = "independent"`; see
#'   [detect_cp_independent()].
#' @param min_seg_len Minimum segment length; see [detect_cp_window()].
#' @return List with
#'   \item{taus}{changepoints of each series;}
#'   \item{yhatB, yhatB_star}{bottom forecasts before and after shrinkage;}
#'   \item{ytilde}{h x (number of series) matrix of final forecasts;}
#'   \item{lambda}{shrinkage penalties;}
#'   \item{models}{model used for each series, `NA` if it was not forecast
#'     directly.}
#' @examples
#' sim <- sim_hier_data(Tn = 80)
#' hier <- new_hierarchy(sim$S, sim$levels)
#' fit <- fit_forecast(sim$Y, hier, h = 3, strategy = "independent",
#'                     betas = 2 * log(80) * c(1, 1, 1, 3), base_model = "mean")
#' fit$taus
#' fit$ytilde
#' @export
fit_forecast <- function(Y, hierarchy, h = 6,
                         strategy = c("topdown", "bottomup", "independent"),
                         eta = 0, w = NULL, soft_inherit_window = 5,
                         cost = c("mean", "gaussian"), n_star = 0,
                         weights = c(bottom = 0.6, mid = 0.2, top = 0.2),
                         tune_lambda = TRUE,
                         reconciliation = c("sum", "ols", "none"),
                         base_model = c("arima", "mean", "xgboost"),
                         betas = NULL, min_seg_len = NULL) {
  strategy <- match.arg(strategy)
  cost <- match.arg(cost)
  reconciliation <- match.arg(reconciliation)
  base_model <- match.arg(base_model)
  h <- check_horizon(h)
  warn_window(w)
  Y <- check_Y(Y, hierarchy$nt)
  if (!is.null(betas) && strategy != "independent") {
    stop("`betas` is only used with strategy = \"independent\".", call. = FALSE)
  }

  taus <- switch(strategy,
    independent = detect_cp_independent(Y, betas = betas, cost = cost,
                                        min_seg_len = min_seg_len),
    topdown = detect_cp_topdown(Y, hierarchy, eta = eta, cost = cost,
                                soft_inherit_window = soft_inherit_window,
                                min_seg_len = min_seg_len),
    bottomup = detect_cp_bottomup(Y, hierarchy, eta = eta, cost = cost,
                                  soft_aggregate_window = soft_inherit_window,
                                  min_seg_len = min_seg_len)
  )

  # Bottom-up reconciliation does not use upper-level base forecasts.
  bottom <- seq_len(hierarchy$nb)
  series <- if (reconciliation == "sum") bottom else seq_len(hierarchy$nt)
  yhat <- matrix(NA_real_, h, hierarchy$nt)
  models <- rep(NA_character_, hierarchy$nt)
  for (j in series) {
    fc <- base_forecast_last_segment(last_segment(Y[, j], taus[[j]]), h = h,
                                     n_star = n_star, model = base_model)
    yhat[, j] <- fc
    models[j] <- attr(fc, "model")
  }

  sr <- structured_fit(hierarchy = hierarchy, h = h, weights = weights,
                       tune = tune_lambda, yhatB = yhat[, bottom, drop = FALSE])
  yhat[, bottom] <- sr$yhatB_star

  ytilde <- switch(reconciliation,
    sum = reconcile(sr$yhatB_star, hierarchy$S),
    ols = reconcile_ols(yhat, hierarchy$S),
    none = yhat
  )
  colnames(ytilde) <- hierarchy$names
  list(taus = taus, yhatB = sr$yhatB, yhatB_star = sr$yhatB_star,
       ytilde = ytilde, lambda = sr$lambda, models = models)
}
