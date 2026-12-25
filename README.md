# hierCP

Changepoint detection and coherent forecasting for hierarchical time series in R.

> Version 0.1.0 contained errors that invalidate its results; see `NEWS.md` and
> the [audit](https://github.com/benedictdebrah/hierCP/blob/main/AUDIT.md). The algorithms have since been corrected and tested.

## What it does

1. Detects changes in mean, in mean and variance, or in level and slope, by exact
   penalised optimal partitioning with PELT pruning. Fixed additive seasonality
   can be removed first.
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

For real data, allow for seasonality, trend and autocorrelation:

```r
fit_forecast(Y, hier, h = 6, period = 12, cost = "trend",
             betas = function(x) cp_penalty(x, "trend", autocorrelation = TRUE))
```

`vignette("seatbelts")` applies this to British road casualties. The detector
places a change at the month the front seat belt law took effect, for drivers and
front passengers but not for rear passengers. Using changepoints made little
difference to forecast accuracy there.

## Main functions

| Function | Purpose |
|---|---|
| `new_hierarchy()` | Define the hierarchy |
| `fit_forecast()` | Detect, forecast and reconcile |
| `rolling_origin()` | Out-of-sample evaluation |
| `detect_cp_window()`, `detect_cp_independent()` | Changepoints in one series, or in every series separately |
| `detect_cp_topdown()`, `detect_cp_bottomup()`, `detect_cp_coupled()` | Changepoints shared across the hierarchy |
| `deseasonalise()` | Remove additive seasonality |
| `cp_penalty()`, `noise_variance()`, `noise_ar1()` | Penalties, with allowance for autocorrelation |
| `base_forecast_last_segment()` | Forecast one segment |
| `gm11_fit()`, `gm11_forecast()`, `arima_lastseg_forecast()`, `xgboost_forecast()` | Base models |
| `reconcile()`, `reconcile_ols()`, `reconcile_forecasts()`, `coherence_ok()` | Reconciliation and coherence check |
| `structured_fit()` | Autoregressions fitted jointly with structured regularization |
| `MASE()`, `RMSSE()`, `AMSE()`, `cp_accuracy()` | Forecast and detection accuracy |
| `sim_hier_data()` | Simulated data |
| `plot_hierarchy()`, `plot_series_cps()` | Plots |

## Do the hierarchical methods help?

Only in some situations; see the
[simulation results](https://github.com/benedictdebrah/hierCP/blob/main/SIMULATION_RESULTS.md). In
one simulated design:

- Accounting for a large change reduced squared forecast error by 60 to 78%
  compared with ignoring it. How it was detected mattered much less.
- With equal false-positive rates, top-down detection found more weak changes
  shared by all series than independent detection, and fewer changes in single
  series. Independent detection is therefore the default.
- MinT reduced errors when autocorrelated noise made levels disagree about the
  last change. Structured regularization did not help once changes were detected.
- `inheritance = "strict"` misses changes that cancel in the total.

## Known limitations

- The default detector assumes independent noise around a constant level.
  **Autocorrelation, trend and seasonality cause false changepoints** unless
  allowed for as above. That also reduces power, more so with strong
  autocorrelation.
- Seasonal effects must be additive and constant. Use at least about 10 cycles.
- Even with independent noise, about 10% of series of length 50 without changes
  give a false changepoint, falling to 3% at length 200.
- Prediction intervals are not implemented.

## Author

Benedict Debrah (author and maintainer).

## Reference

The methodology is based on:

> Akuffo, B. (2025). *An enhanced technique for forecasting hierarchical processes in the presence of changepoints through structured regularization.* PhD Mathematical Statistics proposal presentation, Kwame Nkrumah University of Science and Technology, Kumasi, Ghana.
