# hierCP

Changepoint detection and coherent forecasting for hierarchical time series in R.

> **Under development.** Version 0.1.0 contained errors that invalidate its
> results; see [NEWS.md](NEWS.md) and [AUDIT.md](AUDIT.md). The algorithms have
> since been corrected and tested. Whether the hierarchical strategies or
> structured regularization improve forecasts has **not** been evaluated yet
> ([DEVELOPMENT_PLAN.md](DEVELOPMENT_PLAN.md), Phase 3).

## What it does

1. Detects changes in mean, or in mean and variance, by exact penalised optimal
   partitioning with PELT pruning.
2. Forecasts each series from the observations after its last changepoint, using
   ARIMA (default), the segment mean, XGBoost or GM(1,1).
3. Makes forecasts coherent by bottom-up summation, OLS, WLS or MinT (shrinkage)
   reconciliation, or by structured regularization.
4. Evaluates forecasts by rolling origin, detecting changepoints again in each
   training period.

## Installation

```r
# install.packages("remotes")
remotes::install_github("benedictdebrah/hierCP")
```

## Example

```r
library(hierCP)
sim <- sim_hier_data(Tn = 120, nb = 3, seed = 1)
hier <- new_hierarchy(sim$S, sim$levels, series_names = colnames(sim$Y))

fit <- fit_forecast(sim$Y, hier, h = 6, reconciliation = "mint")
fit$taus
fit$ytilde

rolling_origin(sim$Y, hier, h = 6, initial = 90, reconciliation = "mint")$accuracy
```

## Main functions

| Function | Purpose |
|---|---|
| `new_hierarchy()` | Define the hierarchy |
| `fit_forecast()` | Detect, forecast and reconcile |
| `rolling_origin()` | Out-of-sample evaluation |
| `detect_cp_window()`, `detect_cp_independent()` | Changepoints in one series, or in every series separately |
| `detect_cp_topdown()`, `detect_cp_bottomup()` | Changepoints guided by other levels of the hierarchy |
| `cp_penalty()`, `noise_variance()` | Default penalty |
| `base_forecast_last_segment()` | Forecast one segment |
| `gm11_fit()`, `gm11_forecast()`, `arima_lastseg_forecast()`, `xgboost_forecast()` | Base models |
| `reconcile()`, `reconcile_ols()`, `reconcile_forecasts()`, `coherence_ok()` | Reconciliation and coherence check |
| `structured_fit()` | Autoregressions fitted jointly with structured regularization |
| `MASE()`, `RMSSE()`, `AMSE()`, `cp_accuracy()` | Forecast and detection accuracy |
| `sim_hier_data()` | Simulated data |
| `plot_hierarchy()`, `plot_series_cps()` | Plots |

## Known limitations

- The detectors assume independent noise around a constant level within
  segments. **Autocorrelation, trend and seasonality cause false changepoints.**
  With autocorrelation 0.3, about half of simulated series without changes gave
  one. Raise the penalty with `betas` for such data.
- Even with independent noise, about 10% of series of length 50 without changes
  give a false changepoint, falling to 3% at length 200.
- Prediction intervals are not implemented.

## Author

Benedict Debrah (author and maintainer).

## Reference

The methodology is based on:

> Akuffo, B. (2025). *An enhanced technique for forecasting hierarchical processes in the presence of changepoints through structured regularization.* PhD Mathematical Statistics proposal presentation, Kwame Nkrumah University of Science and Technology, Kumasi, Ghana.
