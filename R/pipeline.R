#' High-level pipeline: detect CPs, base-forecast (XGBoost/full series or GM(1,1)/ARIMA/last segment), reconcile
#' @param Y T x p matrix (columns are series, bottom series first in columns 1:nb, then upper series)
#' @param hierarchy hierarchy object from new_hierarchy()
#' @param h forecast horizon
#' @param strategy "independent" | "topdown" | "bottomup"
#' @export
fit_forecast <- function(Y, hierarchy, h=6, strategy="topdown",
                         eta=0, w=20, soft_inherit_window=5,
                         cost="mean", n_star=8,
                         weights=c(bottom=0.6, mid=0.2, top=0.2),
                         tune_lambda=TRUE,
                         reconciliation="sum") {

  # detect cps
  taus <- switch(strategy,
    independent = detect_cp_independent(Y, hierarchy$levels, w=w, cost=cost),
    topdown     = detect_cp_topdown(Y, hierarchy, eta=eta, w=w,
                                    soft_inherit_window=soft_inherit_window, cost=cost),
    bottomup    = detect_cp_bottomup(Y, hierarchy, eta=eta, w=w,
                                     soft_aggregate_window=soft_inherit_window, cost=cost)
  )

  # bottom forecasts using last segments or full series
  nb <- hierarchy$nb; S <- hierarchy$S
  yhatB <- matrix(NA_real_, nrow=h, ncol=nb)
  for (i in seq_len(nb)) {
    if (length(taus[[i]]) == 0) {
      # No changepoints: use XGBoost on full series
      yhatB[,i] <- xgboost_forecast(Y[,i], h = h)
    } else {
      # Changepoints detected: use last segment with GM(1,1) or ARIMA
      seg <- last_segment(Y[,i], taus[[i]])
      yhatB[,i] <- base_forecast_last_segment(seg, h=h, n_star=n_star)
    }
  }

  # structured regularization (shrink and reconcile)
  sr <- structured_fit(Y=Y, hierarchy=hierarchy, h=h,
                       weights=weights, tune=tune_lambda)

  # reconciliation using shrunk bottom forecasts
  if (reconciliation == "sum") {
    ytilde <- reconcile(sr$yhatB_star, S)
  } else if (reconciliation == "ols") {
    ytilde <- reconcile_ols(sr$yhatB_star, S)
  } else if (reconciliation == "none") {
    ytilde <- sr$yhatB_star
  } else {
    stop(sprintf("Unknown reconciliation method: %s", reconciliation))
  }
  colnames(ytilde) <- hierarchy$names

  list(taus=taus, yhatB=sr$yhatB, yhatB_star=sr$yhatB_star, ytilde=ytilde, lambda=sr$lambda)
}
