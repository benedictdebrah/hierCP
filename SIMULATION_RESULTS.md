# Simulation results (Phase 3)

These studies ask whether the hierarchical methods help. Scripts and full results are in `data-raw/`; every run is seeded.

**Scope.** One hierarchy (4 bottom series, 2 intermediate, 1 total), n = 200, Gaussian noise, changes in mean only. Results may differ for other hierarchies, lengths and data. Many comparisons were made, so differences under about 3 standard errors should not be read as effects.

## 1. Conclusions

1. **Research gate: not passed for a new default.** No hierarchical detector beats independent detection throughout. `"independent"` remains the default.
2. **Hierarchical detection helps when changes are shared, and costs a little when they are not.** At equal false-positive rates, top-down detection found 73% of weak shared changes against 55%, with fewer false changepoints. It found fewer isolated changes (88% against 92%) and fewer staggered ones (87% against 92%).
3. **The coupled detector does not beat the simpler top-down one overall.** It finds slightly more weak shared changes, but gives more false changepoints and takes about five times as long.
4. **Strict inheritance is unsafe.** It missed every change that cancels in the total.
5. **Detecting changes matters far more than sharing them.** Ignoring a large change multiplied squared forecast error by 2.5 to 4.5. With independent noise, all detectors then forecast equally well, within 1% of knowing the true changepoints.
6. **With autocorrelated noise, detection is the bottleneck**, and hierarchical detection or MinT recovers much of the loss when the change is recent.
7. **The proposal's forecasting rule** (XGBoost without changes, GM(1,1) for short segments, ARIMA otherwise) did not beat plain ARIMA in any setting, and was 28% worse when there were no changes.
8. **Structured regularization did not improve forecasts once changes were detected.** It reduced error only when a shared change was ignored, and detecting the change was far better.

## 2. Detection

Script: `simulation_detection.R`. Each detector's penalty multiplier was tuned so that 10% of 500 hierarchies without changes gave any false changepoint. Then 300 data sets per scenario. Jumps are in noise standard deviations; a change is found if a changepoint lies within 10 observations.

Percentage of changes found in the bottom series, and in brackets the mean number of false changepoints per data set:

| Scenario | Independent | Top-down | Bottom-up | Top-down strict | Coupled | All change together |
|---|---|---|---|---|---|---|
| Shared, weak (0.6) | 55 (1.04) | 73 (0.48) | 58 (1.17) | 80 (0.15) | 77 (0.74) | 95 (1.17) |
| Shared (1) | 92 (0.43) | 98 (0.12) | 92 (0.54) | 100 (0.00) | 97 (0.30) | 100 (0.79) |
| Two siblings (1) | 93 (0.27) | 98 (0.09) | 93 (0.36) | 91 (0.19) | 98 (0.23) | 99 (3.05) |
| One series (1) | 92 (0.17) | 88 (0.18) | 92 (0.25) | **46** (0.31) | 88 (0.33) | 91 (3.87) |
| Cancelling (+1, −1) | 95 (0.19) | 95 (0.13) | 95 (0.24) | **0** (0.01) | 95 (0.28) | 100 (2.89) |
| Staggered (1) | 92 (0.43) | 87 (0.57) | 92 (0.50) | **47** (2.15) | 87 (0.78) | 65 (7.82) |
| Shared, strong (3) | 100 (0.08) | 100 (0.03) | 100 (0.16) | 100 (0.01) | 100 (0.21) | 100 (0.84) |

Standard errors of differences from independent detection are at most 1.8 percentage points, except 3.1 for strict inheritance with one series. "All change together" is a multivariate baseline that gives every series the same changepoints, so it is wrong by construction in the middle rows.

Tuned multipliers, against the default 2.5 (`simulation_detection_tuning.csv`): independent 2.61, top-down 2.11, bottom-up 2.40, coupled 1.75. The alignment penalties already make hierarchical detectors stricter, so **at the default multiplier they find fewer changes than they could**. These values are for this hierarchy and length. Use them through `betas`, for example `function(x) cp_penalty(x, multiplier = 2.1)`.

## 3. Forecasts: which detector?

Script: `simulation_forecast.R`. Changes at time 170 ("late", "cancelling") or 120, jumps 2 (weak: 0.7, cancelling: 3). Noise correlation 0.3 between series; `phi` is its autocorrelation. Squared error for 6 steps ahead, 200 data sets. The table gives the ratio to independent detection, using the segment mean and bottom-up reconciliation. Bold: over 3 standard errors from 1.

| phi | Scenario | No changepoints used | True changepoints | Top-down | Bottom-up | Coupled |
|---|---|---|---|---|---|---|
| 0 | No change | 1.00 | 1.00 | 1.00 | 1.00 | 1.01 |
| 0 | Shared | **2.80** | 1.00 | 1.00 | 1.00 | 1.00 |
| 0 | Late | **4.49** | 1.00 | 1.00 | 1.00 | 1.01 |
| 0 | Weak | **1.23** | 0.99 | 1.00 | 1.00 | 1.01 |
| 0 | Cancelling | **2.93** | 0.99 | 1.00 | 1.01 | 1.01 |
| 0.5 | No change | 0.99 | 0.99 | 1.00 | 1.00 | 1.01 |
| 0.5 | Shared | **2.74** | **0.96** | 0.99 | 0.99 | 0.99 |
| 0.5 | Late | **3.22** | **0.77** | **0.90** | 0.95 | **0.86** |
| 0.5 | Weak | **1.07** | **0.87** | 0.98 | 0.99 | **0.96** |
| 0.5 | Cancelling | **2.47** | **0.92** | 0.98 | 0.99 | 0.97 |

## 4. Forecasts: which model?

Ratio to ARIMA with independent detection, bottom-up, 50 data sets. Bold as above.

| phi | Scenario | Segment mean | AR(1) | Proposal's rule |
|---|---|---|---|---|
| 0 | No change | 0.99 | 0.99 | **1.28** |
| 0 | Shared | **0.97** | 0.98 | 1.00 |
| 0 | Late | **0.94** | 0.94 | 1.02 |
| 0 | Weak | 0.99 | 1.00 | 1.03 |
| 0 | Cancelling | 0.97 | 0.97 | **1.13** |
| 0.5 | No change | 1.09 | 1.00 | **1.28** |
| 0.5 | Shared | 1.05 | 1.00 | 1.00 |
| 0.5 | Late | 1.05 | 0.92 | 1.13 |
| 0.5 | Weak | 1.12 | 1.03 | **1.17** |
| 0.5 | Cancelling | 1.20 | 1.02 | **1.25** |

The data suit simple models, so this says little about XGBoost on real data with covariates or nonlinear patterns.

## 5. MinT and changepoints

How do changes affect the MinT covariance? The base forecasts are held fixed (segment mean after the last detected change) and only the source of the residuals varies. Ratios of squared error, independent detection:

| phi | Scenario | Residuals after last change / whole series | Within all segments / after last change |
|---|---|---|---|
| 0 | all five | 1.00 to 1.03, none above 3 SE | 0.99 to 1.00 |
| 0.5 | No change | 1.00 | 1.00 |
| 0.5 | Shared | 0.98 | 1.00 |
| 0.5 | Late | **0.89** | **0.95** |
| 0.5 | Weak | **0.95** | 1.00 |
| 0.5 | Cancelling | 0.98 | 0.98 |

- Ignoring the change when estimating the covariance does harm in some settings. With ARIMA (50 data sets) no difference was detectable.
- Using all segments, each centred separately, was at least as good as using the last segment, and better after a late change. This is not offered as an option yet.
- **The gain comes mainly from repairing detection errors.** When the true, shared changepoints are used with segment means, base forecasts are already coherent and reconciliation changes nothing. MinT helps when levels disagree about where the last change was. With late changes and `phi` 0.5, MinT after independent detection (error 1.25) does better than hierarchical detection with bottom-up (1.30 to 1.36); true changepoints give 1.17.

## 6. Structured regularization

AR(1) models of the bottom series, with the weight chosen by validation, against the same models with weight 0. Ratio of squared error, 200 data sets. Bold as above.

| phi | Scenario | Changes ignored | Detected (independent) | True changepoints |
|---|---|---|---|---|
| 0 | No change | 1.00 | 1.01 | 1.00 |
| 0 | Shared | **0.87** | 1.00 | 1.00 |
| 0 | Late | **0.83** | 1.01 | 1.00 |
| 0 | Weak | 1.00 | 1.00 | 1.00 |
| 0 | Cancelling | 1.00 | 1.00 | 1.00 |
| 0.5 | No change | 1.00 | 1.00 | 1.00 |
| 0.5 | Shared | **0.93** | 1.02 | 1.02 |
| 0.5 | Late | **0.83** | 0.99 | 1.02 |
| 0.5 | Weak | 1.00 | 1.01 | 1.00 |
| 0.5 | Cancelling | 1.00 | 1.02 | 1.02 |

The gain when changes are ignored is small beside that of detection: for the late change with `phi` 0, error was 4.18 without either, 3.46 with regularization and 1.06 with detection. A first run of this study exposed explosive autoregressions, one with an error of 2387; the package no longer selects them, and the table is from the corrected version.

This covers AR(1) models and one common weight only. In particular, it does not test the neural networks of Shiratori et al. (2020).

## 7. Not studied

Other hierarchy sizes and lengths, trend, seasonality, heavy tails, changes in variance or autocorrelation, more than one change per series, and real data.
