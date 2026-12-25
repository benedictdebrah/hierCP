#' Recursive XGBoost forecast from lagged values
#'
#' Requires the suggested package 'xgboost'. Tree models cannot predict outside
#' the range of the training data, so trending series should be differenced
#' first. Trees are grown with `tree_method = "exact"`; other tuning parameters
#' are the 'xgboost' defaults.
#'
#' @param y Numeric vector, longer than the largest lag.
#' @param h Forecast horizon.
#' @param lags Distinct positive integers: the lags used as features.
#' @param nrounds Number of boosting rounds.
#' @return Numeric vector of `h` forecasts.
#' @examplesIf requireNamespace("xgboost", quietly = TRUE)
#' xgboost_forecast(rep(c(0, 5, 2, 8), 15), h = 4, lags = 1:4)
#' @export
xgboost_forecast <- function(y, h, lags = 1:5, nrounds = 100) {
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    stop("Package 'xgboost' is required for this model.", call. = FALSE)
  }
  y <- check_series(y, "y")
  h <- check_horizon(h)
  if (!is.numeric(lags) || length(lags) == 0L || anyNA(lags) || any(lags < 1) ||
      any(lags %% 1 != 0) || anyDuplicated(lags)) {
    stop("`lags` must be distinct positive integers.", call. = FALSE)
  }
  n <- length(y)
  if (n <= max(lags)) {
    stop("Time series too short for the specified lags", call. = FALSE)
  }

  # Row for time t holds y[t - lags], in the order of `lags`.
  lag_features <- function(series, times) {
    matrix(series[outer(times, lags, "-")], nrow = length(times))
  }
  target <- seq.int(max(lags) + 1, n)
  dtrain <- xgboost::xgb.DMatrix(data = lag_features(y, target), label = y[target])
  # "exact" splits midway between observed values. Histogram splits fall on the
  # values themselves, so a prediction of 9.999 would not be treated like 10.
  model <- xgboost::xgb.train(
    params = list(objective = "reg:squarederror", tree_method = "exact",
                  nthread = 1),
    data = dtrain, nrounds = nrounds, verbose = 0
  )
  for (t in n + seq_len(h)) {
    y[t] <- stats::predict(model, xgboost::xgb.DMatrix(data = lag_features(y, t)))
  }
  y[n + seq_len(h)]
}
