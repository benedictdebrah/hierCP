# hierCP audit

Audited commit: `9d9963a` (version 0.1.0). No existing file was changed during the audit.
This describes that commit only; many defects have since been fixed ([NEWS.md](NEWS.md)).
Updated after receiving the original proposal; see [PROPOSAL_REVIEW.md](PROPOSAL_REVIEW.md).
Companion documents: [MATHEMATICAL_METHODOLOGY.md](MATHEMATICAL_METHODOLOGY.md), [DEVELOPMENT_PLAN.md](DEVELOPMENT_PLAN.md).

## 1. Summary

**The package does not currently perform its advertised function.** It runs without error on typical input, which hides this.

1. **No changepoint can ever be detected.** An indexing error in `detect_cp_window()` makes every dynamic-programming value `Inf`. A jump from 0 to 1000 in unit noise returns `integer(0)`.
2. **Changepoints and pipeline forecasts are discarded.** `fit_forecast()` computes them, then calls `structured_fit()`, which recomputes forecasts from the last 24 observations. `strategy`, `eta`, `w`, `cost` and `n_star` do not affect the numerical forecasts.
3. **The regularization has a degenerate tuning objective**, minimised at λ = 0 (no regularization). When the optimiser stops early on small-scale data, aggregates are instead shrunk towards zero.
4. **`reconcile_ols()` is not OLS reconciliation.** It is identical to bottom-up summation.
5. **`gm11_forecast()` is wrong at every horizon**: step 1 is meaningless and later steps lag by one.
6. **`xgboost_forecast()` feeds lags in reversed order** at prediction time.

Existing tests and scripts miss these because they check shapes, or conditions such as "no false positives" that a detector returning nothing always passes.

No result previously produced with this version should be interpreted as evidence about hierarchical changepoint methods.

### Severity register

| ID | Severity | Location | Finding |
|---|---|---|---|
| D1 | Critical | `R/window_partition.R:4,30,35` | DP array off by one; detection always empty |
| D2 | Critical | `R/window_partition.R:51` | Pruning rule includes `beta`, so it discards every candidate including the optimum |
| D3 | Critical | `R/window_partition.R:38` | Candidate "no changepoint so far" is removed after the first step |
| D4 | Critical | `R/window_partition.R:55-57` | `w` caps segment length, forcing false changepoints |
| P1 | Critical | `R/pipeline.R:26-39` | Pipeline forecasts and changepoints overwritten |
| S1 | Critical | `R/structured_reg.R:60-66` | Tuning objective degenerate |
| R1 | Critical | `R/structured_reg.R:24-33` | "OLS" is bottom-up; `ginv(S)` computed and unused |
| G1 | Critical | `R/gm11.R:24-26` | Wrong forecast formula and time index |
| D5 | High | `R/costs.R:36-43` | Gaussian cost crashes when the series level is not near 0 |
| D6 | High | `R/costs.R:12-15` vs `36-43` | "Fast" and "slow" Gaussian costs are different functions |
| D7 | High | all detectors | Penalty ignores noise variance; `log(n)` is too small even at unit variance |
| H1 | High | `R/costs.R:19-22` and its callers | Misalignment arguments effectively reversed; aligned changepoints are penalised |
| H2 | High | `R/detect_topdown.R:39-45`, `R/detect_bottomup.R:48-52` | Post-hoc filter is non-monotone and deletes genuine changes |
| X1 | High | `R/xgboost_forecast.R:41-49` | Lag order reversed; non-contiguous lags crash |
| S2 | High | `R/structured_reg.R:73-81` | Penalty shrinks aggregates towards 0, not towards data |
| P2 | High | `R/pipeline.R:15-21` | Unknown `strategy` silently accepted |
| P3 | Medium | `R/pipeline.R:47-51` | `reconciliation="none"` always errors |
| T1 | High | `tests/` | No `tests/testthat.R`, so `R CMD check` runs no tests; one existing test fails |
| M1 | Medium | `R/metrics.R` | Scaling uses test data, not training data |
| Z1 | Medium | `R/simulate.R:8` | Fixed `set.seed(1L)`: all replicates identical, caller's RNG reset |
| I1 | High | `LICENSE`, `NAMESPACE`, `man/` | Unresolved merge conflict, broken roxygen setup, corrupt Rd |

## 2. What was examined and how

All tracked files were read: 17 R files, 3 test files, 27 Rd files, the vignette, README, two root scripts, configuration, `.Rhistory`, `.RData` (contains only `.Random.seed`), and an overview of RStudio state files.

Code was executed under R 4.6.2 (forecast 9.1.0, xgboost 3.4.2.1, changepoint 2.3, testthat 3.3.2) in a temporary copy outside the repository. Claims below are labelled:

- **[Run]**: observed by executing code.
- **[Derived]**: follows from algebra or reading the source.
- **[Unverified]**: not established here.

To see problems hidden behind D1, defects were repaired one at a time in a scratch re-implementation and compared with an exact O(n²) optimal-partitioning reference and with `changepoint::cpt.mean(method = "PELT")`.

**Limits.** CRAN was unreachable, so the online CRAN incoming checks did not run. Windows, macOS and R-devel were not tested. Simulation counts are modest and meant to expose defects, not to benchmark performance.

## 3. Function-by-function findings

### 3.1 `detect_cp_window()`

**Purpose.** Minimise penalised segment cost, `sum_i C(segment i) + beta * (number of changepoints)`, by optimal partitioning with PELT pruning.

**Implementation.** A DP over `t`. For each candidate segment start `j` it evaluates `F[j-1] + cost(j,t) + beta + extra_penalty(j-1)`, prunes, caps candidates at `w`, then backtracks.

**Inputs / output.** `x`, `w`, `beta` (default `log(n)`), `cost_fun`, `max_cp`, `extra_penalty`. Returns the last index of each non-final segment.

**Assumptions (undocumented).** Piecewise-constant mean, independent errors, unit variance, no missing values.

**Correct? No.** There are four independent defects:

- **D1, indexing.** `F[1] <- -beta` represents F(0), but the recursion reads F(j−1) as `F[j-1]`. At `j = 1` this is `F[0]`, a zero-length vector, which the guard on line 31 silently skips. `F[1]` is then overwritten with `Inf`, and `Inf` propagates. **[Run]** Every `F` is `Inf` and every back-pointer 0. Over 300 random series the code found **0** changepoints; the exact reference found **722**.
- **D2, pruning is not valid PELT.** With K = 0, PELT discards `s` when `F(s) + C(s+1,t) >= F(t)`. The code keeps `s` only when `F(s) + C(s+1,t) + beta < F(t)`. Since `F(t)` is the *minimum* of the left side (absent extra penalties), no candidate can satisfy this, so all are pruned. **[Run]** With D1 alone fixed, a 200-point series with one change yields **199** changepoints.
  The proposal's Theorem 2 has −β where the code has +β, so this is a sign error.
- **D3.** `Rset - 1 >= 1` always drops the start `j = 1`.
- **D4, window.** Retaining the last `w` candidates means no segment can exceed about `w` observations. **[Run]** With D1–D3 fixed and one true change at 100, `w = 20` returns 20, 40, 60, …, 180. The windowed solution differed from the optimum in 182 of 200 random series.

With all four corrected, the result matched the exact optimum and the `changepoint` package in **200 of 200** random series. **[Run]** The approach is sound; this implementation is not.

**Other limitations.**
- **D5.** **[Run]** With `cost = "gaussian"`, 100 of 100 series of N(10, 1) noise crashed ("missing value where TRUE/FALSE needed"); none did at mean 0. The cause: cumulative-sum rounding produces a slightly negative variance for a single point, and `log()` gives `NaN`. Fixing D1 would not cure this.
- No minimum segment length. A one-point segment has zero variance, so the Gaussian cost is about −27.6 per point. **[Run]** Exact optimisation then splits pure noise at 99 of 99 positions.
- `extra_penalty` is ignored in pruning. **[Run]** This gave suboptimal answers in 5 of 300 cases; a penalty-aware rule gave 0 (methodology §3.3).
- `max_cp` keeps the *earliest* changepoints instead of solving a constrained problem, so "last segment" would be wrong.
- `NA` input gives an uninformative error. The cache adds overhead for little reuse.

**Improve.** Rewrite with 0-based state offset, valid pruning, `min_seg_len`, centred data, and no candidate cap. If a window is kept, name it `max_seg_len` and document its effect. Test against exhaustive search.

### 3.2 Segment costs

`segment_cost_mean` (SSE) is correct. Its fast version is algebraically correct but loses precision for uncentred data: **[Run]** maximum error 0.11 at level 1e6 and 1120 at level 1e8. Centring first largely avoids this.

`segment_cost_gaussian` uses the `n-1` variance; the fast version uses `n`. **[Run]** For (1,2,4,8): 9.04 versus 7.89. The slow version is `NA` for one point. The `n` version is the profile likelihood and is the one that satisfies the PELT condition (methodology §2).

### 3.3 `detect_cp_independent()`

**Purpose.** Separate penalised segmentation for each column: the no-sharing baseline.

**Implementation.** A loop over `detect_cp_window()`. `levels` is accepted and never used.

**Inputs / output.** `Y` (T × p), `levels`, `betas`, `w`, `cost`. Returns a list of p integer vectors.

**Assumptions.** As 3.1, and a common `beta = log(T)` suits every series.

**Correct?** The design is legitimate; it returns nothing because of D1. After repair, D7 applies. **[Run]** Exact detection on pure noise, n = 200, 200 replicates, proportion with at least one false changepoint:

| Noise sd | β = 0.5 log n | β = log n | β = 2 log n |
|---|---|---|---|
| 0.5 | 0.035 | 0.000 | 0.000 |
| 1 | 1.000 | 0.780 | 0.035 |
| 2 | 1.000 | 1.000 | 1.000 |

**Limitations.** Independent changepoints are not consistent across the hierarchy, and nothing adjusts for the number of series. Autocorrelation will inflate false positives further.

**Improve.** Use `beta_j = c * sigma_j^2 * log(n)` with a robust variance estimate, and validate dimensions.

### 3.4 `detect_cp_topdown()`

**Purpose.** Let parent changepoints guide children.

**Implementation.** Detect at level 0. For each lower level, add `eta * misalignment_R(t, parent_tau)` as a position penalty, then discard child changepoints farther than `soft_inherit_window` from every parent changepoint, *unless that would discard all of them*.

**Inputs / output.** `Y`, `hierarchy`, `eta` (default 0), `w`, `soft_inherit_window`, `cost`. Returns a list of changepoints.

**Assumptions.** Real child changes are visible at the parent; adjacent levels differ by exactly 1; variance is comparable across levels.

**Correct? No. Hierarchical sharing is not properly implemented**, even after repairing 3.1:

- **H1.** The function itself matches eq. 9 of the proposal; the way it is called does not. `misalignment_R(tau_i, tau_j)` sums, over `tau_j`, the distance to the nearest `tau_i`. Called with one candidate and all parent changepoints, it sums the distance from the candidate to **every** parent changepoint. **[Run]** With parents {40, 100, 160}, a perfectly aligned candidate at 100 is penalised 120. In a repaired detector with true changes at 40 and 160, both exactly on parent changepoints, `eta = 2` removed both; the nearest-distance version kept both.
- **H2.** **[Run]** Parent {100}: child {20, 60} keeps {20, 60}, but child {20, 60, 103} keeps only {103}. Adding a detection deletes two others. The result minimises no stated objective.
- **Penalty by level.** `log(n)/(1+level)` has no derivation in the repository and differs from the proposal's eq. 14. **[Run]** On pure noise with four unit-variance bottoms, a repaired detector gave false changepoints at both levels in 100 of 100 replicates.
- **Cancellation.** **[Run]** Opposite jumps of +3 and −3 were detected in each bottom and were absent in the aggregate. Top-down filtering relies on the series where such changes are invisible.
- With the default `eta = 0`, no sharing occurs in the fit, only the filter.
- Children whose parent is more than one level away get no parent. **[Run]**

**Improve.** Replace with one explicit coupled objective (methodology §4). Keep the current procedure only as a documented heuristic baseline.

### 3.5 `detect_cp_bottomup()`

**Purpose.** Let child changepoints inform parents.

**Implementation.** Mirror image of 3.4: detect at the deepest level, move up, penalise and filter by the pooled child changepoints.

**Inputs / output.** As 3.4, with `soft_aggregate_window`.

**Assumptions.** Parent changes originate as detected child changes.

**Correct? No**, for the same reasons (H1, H2, penalty scale). H1 is worse here because pooled child changepoints are more numerous, so the penalty grows with the number of children. The filter does not use effect sizes or signs, although the parent's jump is exactly the sum of its children's jumps.

**Limitations.** Small changes shared by many children can be detectable only in the aggregate; this scheme tends to delete them when any other parent changepoint matches. Setting `soft_aggregate_window = 0` disables filtering instead of requiring exact matches.

**Improve.** Same as 3.4, or test shared changes directly on the bottom-level vector (methodology §4.3).

### 3.6 `structured_fit()`

**Purpose.** Adjust bottom forecasts so implied upper-level forecasts are controlled.

**Implementation.** (1) Forecast each bottom series from its last 24 points. (2) Choose λ by minimising `(w_mid + w_top) * sum_h yhat_U' diag(lambda) yhat_U` over λ ≥ 0. (3) Return `w_B * (w_B I + w_U H' diag(lambda) H)^{-1} yhat_B`.

**Inputs / output.** `Y`, `hierarchy`, `h`, `weights`, `lambda`, `tune`. Returns `yhatB`, `yhatB_star`, `lambda`.

**Assumptions.** Smaller upper forecasts are better; data scale is irrelevant to the optimiser. Neither holds.

**Is there a clear objective?** Only for step 3. Given λ, it exactly minimises `w_B ||b - bhat||^2 + w_U b' H' diag(lambda) H b`; a numerical optimiser agreed. **[Run]** However:

- **S1.** Step 2 is linear in λ with non-negative coefficients, so λ = 0 is always a minimiser. **[Run]** On default simulated data λ = 0 and output equals input. The step contains no measure of forecast accuracy.
- **Scale dependence. [Run]** Multiplying that data by 0.001 makes the optimiser stop at λ ≈ 1, and total forecasts shrink to **0.333** of their base value. Changing units changes the forecasts.
- **S2.** With λ = 1 the penalty pulls totals to zero. **[Run]** Three series near 100 became about 32.7, 32.6 and 34.1.
- It ignores the changepoints and upper-level data completely, and forecasts beyond the sample although the comment says "in-sample".
- `mid` and `top` weights are only ever used as a sum.
- **[Run]** It errors for a hierarchy with no upper level.

**Relation to literature.** The name and the bottom/mid/top weights resemble Shiratori, Kobayashi and Takano (2020), who add upper-level terms while fitting bottom predictors. That paper regularises upper-level *forecasts* using data; this code penalises their *magnitude*. The proposal confirms the link: it cites that paper, and its eq. 35 penalises upper-level errors. The code does not implement that equation.

**Improve.** Penalise upper-level *errors*, and choose λ by rolling-origin validation (methodology §6).

### 3.7 `fit_forecast()`

**Purpose.** Pipeline: detect, forecast the last regime, regularise, reconcile.

**Inputs / output.** `Y`, `hierarchy`, `h`, `strategy`, tuning values, `reconciliation`. Returns `taus`, `yhatB`, `yhatB_star`, `ytilde`, `lambda`.

**Assumptions.** Column order matches rows of `S`, bottom first (not checked); upper series equal the sums of bottoms (not checked); no seasonality.

**Correct? No.**

- **P1. [Run]** Replacing `xgboost_forecast` with a function returning 1e9 leaves the output identical. Injecting arbitrary changepoints leaves `ytilde` identical. Replacing the upper-level data leaves `ytilde` identical.
- **P2. [Run]** `strategy = "mint"`, `"ols"` and `"nonsense"` all run and match `"topdown"`. `example_usage.R` uses "ols" and "mint" this way and reports "A2 mint coherence PASS". MinT does not exist in this package.
- **P3. [Run]** `reconciliation = "none"` errors, assigning `nt` names to `nb` columns.
- A second `fit_forecast()` and `last_segment()` in `R/forecast_and_reconcile.R` are overwritten by file load order. `reconcile_sum()` there is unused.

Switching to a different model family depending on whether a change was detected also has no stated justification; it confounds the value of changepoints with the choice of model.

**Improve.** Pass forecasts explicitly into the next stage, use one base-model interface, validate all arguments, and return a classed object.

### 3.8 `reconcile_ols()` and reconciliation

**Purpose (claimed).** OLS projection onto coherent forecasts.

**Implementation.** Computes `G <- ginv(S)`, ignores it, returns `S %*% yhatB`.

**Inputs / output.** h × nb bottom forecasts and `S`. Returns h × nt forecasts.

**Correct? No (R1).** **[Run]** Output is bitwise identical to `reconcile()`. The interface makes OLS impossible: OLS needs base forecasts for *all* series. Using `G` on bottom forecasts would still change nothing, since `G S = I`. For base forecasts (1, 2, 3; total 10), OLS gives (2, 3, 4; 9); this function rejects such input as non-conformable.

`reconcile()` is correct bottom-up aggregation and is numerically stable. `coherence_ok()` applied to it is a tautology. The tolerance is absolute: **[Run]** it accepts clearly incoherent forecasts of order 1e-8.

`library(MASS)` inside a function alters the user's search path and is unacceptable on CRAN.

**Improve.** Accept all-level forecasts; add OLS, WLS and MinT with shrinkage; use a relative tolerance.

### 3.9 `gm11_fit()` and `gm11_forecast()`

**Purpose.** GM(1,1) grey model: exponential fit to cumulative sums, intended for short positive series.

**Implementation.** `gm11_fit()` estimates a and b by least squares from x(k) = −a z(k) + b; this matches the standard form. `gm11_forecast()` attempts the time-response function.

**Inputs / output.** Vector of length ≥ 4 → list `a`, `b`, `x1_1`; then `h`, `n_obs` → h forecasts.

**Assumptions.** Positive data, near-exponential growth, a not near 0. None is checked.

**Correct?** The fit is right in ordinary cases; the forecast is not (**G1**). The wrong sign comes from eq. 51 of the proposal; its eq. 52 is correct. The first difference subtracts the wrong quantity, and the exponent is one step early. **[Run]**

| Series | Coded forecast | Correct GM(1,1) |
|---|---|---|
| 5, 6, 7, 8, 9 | 67.65, 10.32, 11.79, 13.46 | 10.32, 11.79, 13.46, 15.38 |
| 100 × 1.1^k, k = 0..7 | 2042.5, 214.1, 235.5, 259.0 | 214.1, 235.5, 259.0, 284.9 |
| about 10, flat | −5015, 9.99, 9.97, 9.95 | 9.99, 9.97, 9.95, 9.93 |

**Limitations.** **[Run]** A constant series gives −1.1e17 at step 1, and zeros give a singular-matrix error. Even the correct formula is unsafe on zero-mean data: for six N(0,1) values, the 90th percentile of the largest absolute forecast (h ≤ 6) was 244 and the 99th about 4e11. The normal equations via `t(B) %*% B` are also less stable than QR.

**Improve.** Correct the index, use QR, handle a → 0 by its linear limit, require positive data, and fall back to a mean forecast. GM(1,1) should be opt-in, not a default.

### 3.10 `sim_hier_data()`

**Purpose.** Two-level data with known mean shifts.

**Implementation.** Bottom means are random walks over regimes with Uniform(−1, 1) steps, plus Gaussian noise. The top is the sum.

**Inputs / output.** `Tn`, `nb`, `cps_bottom`, `noise`. Returns `Y`, `S`, `levels`.

**Correct?** Data are coherent. As a research tool it is unsuitable:

- **Z1.** `set.seed(1L)` inside the function. **[Run]** Repeated calls are identical, so Monte Carlo replication is impossible, and the caller's RNG is reset.
- Jump size cannot be set. **[Run]** Default jumps are −0.26, 0.15, −0.60 and 0.89 noise sd; most are hard to detect at this length. Scenarios A1 "subtle", A2 "large, delta = 5" and A3 "mixed" in `example_usage.R` are **the same dataset**.
- True changepoints are not returned (`example_usage.R` reads a non-existent `true_cps`).
- **[Run]** `nb = 4` with defaults fails with "subscript out of bounds". Bottom columns have empty names.
- One hierarchy shape; no autocorrelation, cross-correlation, seasonality, heavy tails or variance changes.

**Improve.** Explicit jump sizes, optional `seed` that restores the RNG, returned truth, arbitrary `S`, and structured noise.

### 3.11 Other functions

| Function | Finding |
|---|---|
| `xgboost_forecast()` | **X1.** Trained with lag 1 first, predicts with lag 5 first. **[Run]** On an exactly periodic series 0,0,0,0,10,3,7 it returns 0, 0, 1.27, 7, 1.73, 0, 4.27; correcting the order reproduces the first five values. On AR(0.8), 30 replicates, MSE was 3.40 coded, 2.54 with order fixed, 1.87 for AR(1) (standard errors 0.36–0.53, so indicative only). `lags = c(1, 12)` crashes. It cannot extrapolate a trend. Passing `objective` outside `params` is deprecated and xgboost warns it will become an error. |
| `arima_lastseg_forecast()` | Thin `auto.arima` wrapper; `n_star` unused; no seasonal frequency. Empty input errors. |
| `base_forecast_last_segment()` | Sends segments of 4–8 points to GM(1,1), the least reliable model here. |
| `new_hierarchy()` | Does not check that bottom rows of `S` form an identity. **[Run]** A reversed `S` is accepted. |
| `get_parent_child_map()` | Correct for balanced trees and grouped structures; misses parents when levels skip. |
| `MASE`, `RMSSE`, `AMSE` | **M1.** Scale is computed from the evaluation values; standard definitions use training data. **[Run]** Returns `NA` at horizon 1 and 1e12 for constant actuals. AMSE measures bias, which should be stated. |
| `plot_hierarchy`, `plot_series_cps` | Work; column names are undeclared global variables. |

## 4. Tests, documentation and infrastructure

**Tests. [Run]** Four expectations pass and one test errors (`H_from_S` rejects the 1 × 1 hierarchy). None checks a numerical value against a known answer. Without `tests/testthat.R`, `R CMD check` never runs them.

**`R CMD check --no-manual` [Run]:** 8 WARNINGs, 2 NOTEs. One warning is a locale problem in the audit environment; the rest belong to the package:

- `man/sim_hier_data.Rd` starts with stray text `igi`.
- `library(MASS)` in code; `matrixStats` imported but unused.
- Undocumented exports and arguments; `detect_cp_window` signature mismatch.
- Vignette not recognised: doubled backslashes in its header. It also has an unclosed code fence and evaluates no code.

**Other.**

- `LICENSE` contains unresolved merge-conflict markers. For CRAN it must be the two-line stub (`YEAR`, `COPYRIGHT HOLDER`).
- `NAMESPACE` has hand-written lines above the roxygen header, so roxygen2 will treat it as not its own **[Derived]**. This likely explains why `xgboost_forecast` is documented but not exported.
- `detect_cp_window()` has lost its roxygen block; regenerating documentation would drop its help page and export.
- `.RData`, `.Rhistory` and `.Rproj.user/` are tracked despite `.gitignore`.
- The README claims "state-of-the-art methods", OLS reconciliation and robust forecasting. These are not supported by the code. Half of its function list is spliced around a duplicated heading.
- `.Rhistory` shows calls to features absent from the code (`compute_level_penalties`, `align_penalty_fn`, a "guarded" zip), so another version may exist.

## 5. Answers to the specific questions

| Question | Answer |
|---|---|
| Is PELT pruning mathematically valid? | **No.** It prunes the optimum itself, and it is unreachable today because of D1. |
| Is hierarchical sharing properly implemented? | **No.** The penalty is reversed, the filter is non-monotone, and it is off by default. |
| Does structured regularization have a clear objective? | **Partly.** The shrinkage step does; the λ selection is degenerate. |
| Is forecasting numerically reliable? | **No.** GM(1,1) and XGBoost have formula or ordering errors. The ARIMA wrapper is usable. |
| Is reconciliation reliable? | Bottom-up summation is. OLS and MinT do not exist. |

## 6. Minimal reproduction

From the root of a checkout of `9d9963a` (not the current code):

```r
for (f in list.files("R", full.names = TRUE)) source(f)
set.seed(1)

detect_cp_window(c(rnorm(50), rnorm(50, 1000)))              # integer(0)
try(detect_cp_window(rnorm(200, 10), cost_fun = segment_cost_gaussian))  # error
gm11_forecast(gm11_fit(c(5, 6, 7, 8, 9)), 2, 5)              # 67.65 10.32
misalignment_R(100, c(40, 100, 160))                         # 120, though aligned

sim <- sim_hier_data(Tn = 100)
hier <- new_hierarchy(sim$S, sim$levels)
yb <- matrix(rnorm(6), 2)
identical(reconcile_ols(yb, sim$S), reconcile(yb, sim$S))    # TRUE

a <- fit_forecast(sim$Y, hier)
xgboost_forecast <- function(y, h, ...) rep(1e9, h)
identical(a, fit_forecast(sim$Y, hier))                      # TRUE
identical(a$ytilde, fit_forecast(sim$Y, hier, strategy = "nonsense")$ytilde)  # TRUE
```
