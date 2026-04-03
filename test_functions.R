# Test script for hierCP package
# Load all R files
r_files <- list.files("R/", pattern = "\\.R$", full.names = TRUE)
for (file in r_files) {
  source(file)
}

# Load required libraries
library(stats)
library(forecast)
library(ggplot2)
library(matrixStats)
library(MASS)
library(xgboost)

# Test 1: Basic functionality
cat("Test 1: Basic pipeline\n")
sim <- sim_hier_data(Tn=80, nb=2)
Y <- sim$Y; S <- sim$S; lev <- sim$levels
hier <- new_hierarchy(S=S, levels=lev, series_names=colnames(Y))
res <- fit_forecast(Y, hier, h=6, strategy="topdown")
print(dim(res$yhatB))
print(length(res$taus))

# Test 2: XGBoost forecast
cat("\nTest 2: XGBoost forecast\n")
y <- rnorm(50)
forecasts <- xgboost_forecast(y, h=5)
print(length(forecasts))
print(forecasts)

# Test 3: GM(1,1) forecast
cat("\nTest 3: GM(1,1) forecast\n")
seg <- rnorm(6)
gm_fit <- gm11_fit(seg)
gm_forecast <- gm11_forecast(gm_fit, h=3, n_obs=length(seg))
print(gm_forecast)

# Test 4: ARIMA forecast
cat("\nTest 4: ARIMA forecast\n")
arima_forecast <- arima_lastseg_forecast(seg, h=3)
print(arima_forecast)

# Test 5: Changepoint detection
cat("\nTest 5: Changepoint detection\n")
taus <- detect_cp_independent(Y, lev, w=15, cost="mean")
print(length(taus))
print(sapply(taus, length))

cat("\nAll tests completed successfully!\n")