# hierCP

Changepoint detection and coherent forecasting for hierarchical time series in R.

> **Under development.** Version 0.1.0 contained errors that invalidate its
> results; see [NEWS.md](NEWS.md) and [AUDIT.md](AUDIT.md). The core algorithms
> have since been corrected and tested. The hierarchical detection strategies
> and structured regularization are still being redesigned
> ([DEVELOPMENT_PLAN.md](DEVELOPMENT_PLAN.md)).

## What it does

1. Detects changes in mean, or in mean and variance, by exact penalised optimal
   partitioning with PELT pruning.
2. Forecasts each series from the observations after its last changepoint, using
   ARIMA (default), the segment mean, XGBoost or GM(1,1).
3. Makes forecasts coherent by bottom-up summation or OLS reconciliation.

## Installation

```r
# install.packages("remotes")
remotes::install_github("benedictdebrah/hierCP")
```

## Example

```r
library(hierCP)
set.seed(1)
n <- 120
bottom <- cbind(A = 20 + rnorm(n) + 4 * (seq_len(n) > 60),
                B = 10 + rnorm(n))
Y <- cbind(bottom, Total = rowSums(bottom))
hier <- new_hierarchy(rbind(diag(2), 1), levels = c(1, 1, 0),
                      series_names = colnames(Y))

# Penalty proportional to the noise variance of each series
sigma2 <- apply(Y, 2, function(y) (mad(diff(y)) / sqrt(2))^2)
fit <- fit_forecast(Y, hier, h = 6, strategy = "independent",
                    betas = 2 * sigma2 * log(n), reconciliation = "ols")
fit$taus
fit$ytilde
```

## Main functions

| Function | Purpose |
|---|---|
| `new_hierarchy()` | Define the hierarchy |
| `detect_cp_window()` | Changepoints in one series |
| `detect_cp_independent()` | Changepoints in every series separately |
| `detect_cp_topdown()`, `detect_cp_bottomup()` | Hierarchical strategies (experimental) |
| `fit_forecast()` | Detect, forecast and reconcile |
| `base_forecast_last_segment()` | Forecast one segment |
| `gm11_fit()`, `gm11_forecast()`, `arima_lastseg_forecast()`, `xgboost_forecast()` | Base models |
| `reconcile()`, `reconcile_ols()`, `coherence_ok()` | Bottom-up and OLS reconciliation; coherence check |
| `structured_fit()` | Shrinkage of bottom forecasts (under revision) |
| `sim_hier_data()` | Simulated example data |
| `MASE()`, `RMSSE()`, `AMSE()` | Scaled forecast errors |
| `plot_hierarchy()`, `plot_series_cps()` | Plots |

## Known limitations

- The default penalties ignore noise variance and give many false changepoints.
  Set `betas` as in the example.
- The detectors assume independent noise around a constant level within
  segments. Trend, seasonality and autocorrelation cause false changepoints.
- MinT reconciliation and prediction intervals are not implemented.

## Author

Benedict Debrah (author and maintainer).

## Reference

The methodology is based on:

> Akuffo, B. (2025). *An enhanced technique for forecasting hierarchical processes in the presence of changepoints through structured regularization.* PhD Mathematical Statistics proposal presentation, Kwame Nkrumah University of Science and Technology, Kumasi, Ghana.
