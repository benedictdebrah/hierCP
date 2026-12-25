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
* `structured_fit()` no longer changes forecasts depending on data units.

## Changed defaults

* ARIMA is the default model. GM(1,1) (`n_star`) and XGBoost (`base_model`) are
  optional, and 'xgboost' is a suggested package.

## New

* `min_seg_len`, `betas` and `base_model` arguments; `models` in the result.

## Known limitations

* Default penalties do not adjust for noise variance and give many false
  changepoints. The top-down and bottom-up strategies are experimental.
* `structured_fit()` has no effect with its default settings.
* The simulator uses a fixed seed; scaled error metrics use evaluation data.
