#' XGBoost Forecasting for Full Series
#'
#' Forecasts h steps ahead using XGBoost on the full time series.
#' Uses lagged values as features for prediction.
#'
#' @param y Numeric vector of time series values
#' @param h Integer, forecast horizon
#' @param lags Integer vector of lag orders to use as features (default 1:5)
#' @param nrounds Number of boosting rounds for XGBoost (default 100)
#' @return Numeric vector of length h with forecasts
#' @export
xgboost_forecast <- function(y, h, lags = 1:5, nrounds = 100) {
  n <- length(y)
  max_lag <- max(lags)

  if (n <= max_lag) {
    stop("Time series too short for the specified lags")
  }

  # Create feature matrix and target
  n_obs <- n - max_lag
  X <- matrix(NA, nrow = n_obs, ncol = length(lags))
  Y <- y[(max_lag + 1):n]

  for (i in seq_along(lags)) {
    lag <- lags[i]
    X[, i] <- y[(max_lag - lag + 1):(n - lag)]
  }

  # Train XGBoost model
  dtrain <- xgboost::xgb.DMatrix(data = X, label = Y)
  model <- xgboost::xgb.train(
    data = dtrain,
    nrounds = nrounds,
    verbose = 0,
    objective = "reg:squarederror"
  )

  # Iterative forecasting
  forecasts <- numeric(h)
  current_features <- tail(y, max_lag)

  for (step in 1:h) {
    pred_matrix <- matrix(current_features, nrow = 1)
    pred <- predict(model, pred_matrix)
    forecasts[step] <- pred

    # Update features: shift left and add prediction
    current_features <- c(current_features[-1], pred)
  }

  return(forecasts)
}