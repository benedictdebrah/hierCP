# hierCP 0.1.0.9000

Numerical results differ from version 0.1.0, whose detection and forecasting
results were not valid (see `AUDIT.md` in the repository).

## Corrections

* `detect_cp_window()` never returned a changepoint. It is now an exact
  optimiser with valid pruning.
* The window `w` forced false changepoints. It is deprecated and ignored.
* The Gaussian cost no longer fails when the data have a large mean, and
  `segment_cost_gaussian()` uses the maximum likelihood variance.
* `max_cp` now gives the best segmentation of that size, not the first
  changepoints.
* `fit_forecast()` now uses the changepoints and forecasts it computes, and
  rejects unknown options such as `strategy = "mint"`.
* `gm11_forecast()` had a wrong first forecast and lagged by one step.
* `xgboost_forecast()` used lags in the wrong order; any set of lags now works.
* `reconcile_ols()` returned bottom-up forecasts. It now performs OLS
  reconciliation and **requires base forecasts of all series**.
* The hierarchical strategies no longer penalise changepoints that agree with
  those of a parent or child.
* `coherence_ok()` uses a relative tolerance, so it no longer depends on units.
* Invalid hierarchies, such as a summing matrix with the bottom series last, are
  rejected. Unbalanced and grouped hierarchies work.

## Changed interface and defaults

* The default penalty is `cp_penalty()`, proportional to the noise variance. It
  was `log(n)`, or 1. A user-supplied cost function now needs `beta`.
* The Gaussian cost uses segments of at least 5 observations by default.
* `fit_forecast()`: the default strategy is `"independent"`. The result has
  `base` (base forecasts), `models` and `lambda`. `weights` and `tune_lambda` are
  gone.
* `detect_cp_topdown()` and `detect_cp_bottomup()`: `eta` multiplies the noise
  variance and the capped distance to the nearest guiding changepoint. The
  factor that grew with the level is gone. `inheritance` is applied within the
  optimisation, not afterwards.
* `structured_fit()` is new: autoregressions of the bottom series are fitted
  jointly, penalising the errors of upper series. It takes data, not forecasts.
  The previous version had no effect with its default settings.
* `MASE()`, `RMSSE()` and `AMSE()` need the training data in `train`.
* `sim_hier_data()` no longer always gives the same data; use `seed`. It returns
  the true `means` and `cps`.
* ARIMA is the default model. GM(1,1) (`n_star`) and XGBoost (`base_model`) are
  optional, and 'xgboost' is a suggested package.

## New

* `reconcile_forecasts()`: bottom-up, OLS, WLS and MinT with shrinkage.
* `rolling_origin()`, `cp_accuracy()`, `cp_penalty()`, `noise_variance()`.
* `detect_cp_coupled()` and `strategy = "coupled"`: all series segmented under one
  objective.
* `deseasonalise()` and the `period` argument of `fit_forecast()` for additive
  seasonality.
* `cost = "trend"` and `segment_cost_trend()` for changes in level and slope.
* `strategy = "none"` ignores changepoints, for comparison.
* Vignette on road casualties and the seat belt law.
* `cp_penalty(autocorrelation = TRUE)` and `noise_ar1()` for autocorrelated noise.
  `betas` may be a function of the series, so that penalties are recomputed in
  every training period.
* Arguments `min_seg_len`, `betas`, `base_model`, `inheritance` and `align_cap`.
* `sim_hier_data()` accepts jump sizes, any hierarchy, and correlated noise.

## Known limitations

* By default, trend, seasonality and autocorrelation cause false changepoints. See
  `cost`, `period` and `cp_penalty()`.
* Seasonal effects must be additive and constant.
* In simulations the hierarchical strategies improved on independent detection
  only when changes were shared (see `SIMULATION_RESULTS.md` in the repository).
