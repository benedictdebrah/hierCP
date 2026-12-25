# Project state

Updated 25 December 2026, at the end of Phase 4. Next actions: [NEXT_STEPS.md](NEXT_STEPS.md).

## 0. Read this first

- Branch `claude/amazing-allen-7ci0aq`. Each push needs the user's approval; the last approved one ended at `d161b7b` (Phase 4). Compare `git status -sb` with the remote. `main` holds only the original code; there is no pull request.
- Phases 0 to 4 are complete. Phase 5 (CRAN preparation) is approved; the local work is done and the remaining steps need the user (NEXT_STEPS §2).

## 1. Objective and requirements

Turn the repository into a scientifically rigorous, reproducible, well-tested and documented R package, **hierCP**, for serious statistical research and eventual CRAN submission. It detects changepoints in hierarchical time series, forecasts from the last regime, and reconciles forecasts.

Requirements stated by the user:

- Understand and state the actual mathematics; never fabricate results or claim correctness without verification.
- Preserve the original code. It remains in commit `9d9963a` (local tag `v0.1.0-original`).
- Do not push until told to.
- Claude must not be a commit author.
- Author and maintainer: Benedict Debrah. Baah Kusi removed. Cite Buckman Akuffo.

The method comes from a 46-slide PDF: Buckman Akuffo, "An enhanced technique for forecasting hierarchical processes in the presence of changepoints through structured regularization", KNUST, August 2025. The PDF is not in the repository; `PROPOSAL_REVIEW.md` summarises and corrects it.

## 2. Architecture

Conventions: `Y` is time x series; `S` is all series x bottom series with the **bottom series first** (identity block on top); level 0 is the top; a changepoint is the **last index of a segment**.

Flow: `new_hierarchy()` → detection → `last_segment()` → base forecast → reconciliation, all wrapped by `fit_forecast()` and evaluated by `rolling_origin()`.

| File in `R/` | Contents | Change in Phase 2 |
|---|---|---|
| `window_partition.R` | `detect_cp_window()`: exact PELT (`pelt`), exact solution with at most `max_cp` changes (`segment_neighbourhood`), position penalties, minimum segment length | Default penalty and Gaussian minimum length changed |
| `costs.R` | Segment costs, `misalignment_R()` | Unchanged since Phase 1 |
| `penalty.R` | `noise_variance()`, `noise_ar1()`, `cp_penalty()` (option `autocorrelation`) | New |
| `detect_independent.R` | `detect_cp_independent()`, `series_penalties()` | Changed |
| `detect_topdown.R` | `detect_cp_topdown()`, shared engine `detect_sequential()`, `alignment_penalty()` | Rewritten |
| `detect_coupled.R` | `detect_cp_coupled()`: one objective, exact block updates, three starts | New in Phase 3 |
| `seasonal.R` | `deseasonalise()`: robust start, then joint least squares with detected segments; bottom effects are summed upward | New in Phase 4 |
| `detect_bottomup.R` | `detect_cp_bottomup()` | Rewritten |
| `hierarchy.R` | `new_hierarchy()` (now validates), `H_from_S()`, `get_parent_child_map()` (now supports unbalanced trees) | Rewritten |
| `reconcile.R` | `reconcile()`, `reconcile_ols()`, `reconcile_forecasts()` (bu, ols, wls_struct, wls_var, mint_shrink), `coherence_ok()` (relative tolerance) | New |
| `structured_reg.R` | `structured_fit()`: proposal eq. 35 as joint GLS for autoregressions; `validate_lambda()`; `ensure_colnames()` | Rewritten, new interface |
| `pipeline.R` | `fit_forecast()`, `rolling_origin()` | Rewritten, new interface |
| `base_models.R` | `base_forecast_last_segment()`; result has attributes `model` and `residuals` | Changed |
| `arima_lastseg.R`, `gm11.R`, `xgboost_forecast.R` | Base models | ARIMA refactored to supply residuals |
| `metrics.R` | `MASE()`, `RMSSE()`, `AMSE()` (now require `train`), `cp_accuracy()` (one-to-one matching) | Rewritten |
| `simulate.R` | `sim_hier_data()`: seed, jumps, any `S`, `rho`, `phi`; returns `means` and `cps` | Rewritten |
| `utils.R`, `segments.R`, `plotting.R`, `hierCP-package.R` | Checks, helpers, plots | Small additions |

## 3. Other files created or modified

| File | Purpose |
|---|---|
| `AUDIT.md` | Audit of the **original** code, with evidence |
| `MATHEMATICAL_METHODOLOGY.md` | Definitions, valid recursions, proofs, references |
| `PROPOSAL_REVIEW.md` | Errors in the proposal and recommended method |
| `DEVELOPMENT_PLAN.md` | Phases, acceptance criteria, decisions |
| `NEWS.md` | Changes for users |
| `README.md`, `vignettes/hierarchical-changepoints.Rmd` | User documentation, updated in Phase 2 |
| `inst/CITATION` | Package and Akuffo citation |
| `LICENSE`, `LICENSE.md` | CRAN stub and full MIT text (merge conflict resolved) |
| `DESCRIPTION`, `NAMESPACE`, `man/` | Version 0.1.0.9000; generated documentation |
| `.github/workflows/R-CMD-check.yaml` | CI for 5 configurations |
| `.Rbuildignore` | Excludes development files |
| `tests/testthat.R`, `tests/testthat/` | `helper-reference.R` (exhaustive search), and one file per topic |
| `data-raw/penalty_calibration.R`, `.csv` | False-positive simulation for the default penalties, and its results |
| `data-raw/autocorrelation_penalty.R`, `simulation_detection.R`, `simulation_forecast.R` and their `.csv` files | Phase 3 studies |
| `data-raw/seasonal_adjustment.R`, `seatbelts_evaluation.R` and `.csv` | Phase 4 studies |
| `vignettes/seatbelts.Rmd`, `_pkgdown.yml` | Case study; site configuration (not deployed; needs a `url`) |
| `SIMULATION_RESULTS.md` | Phase 3 findings and the research-gate decision |
| `data-raw/hts_reference.R` | Reference values for the reconciliation tests |
| `example_usage.R`, `test_functions.R` | Original scripts, updated; jump sizes are illustrative |
| `CLAUDE.md`, `memory/` | Instructions and this handoff |

Removed: `R/forecast_and_reconcile.R` (duplicated or unused functions). Untracked but still on disk: `.RData`, `.Rhistory`, `.Rproj.user/`.

## 4. Completed work

**Audit.** Main findings: the original detector always returned nothing; the pipeline discarded its own results; "OLS" was bottom-up; GM(1,1) and XGBoost forecasts were wrong; the tuning objective was degenerate.

**Phase 0.** Licence, test runner, CI file, generated documentation, dependency cleanup, untracked local files.

**Phase 1.** Exact detector, valid pruning, stable Gaussian cost, pipeline fixed, GM(1,1), XGBoost lag order, OLS. At the end of Phase 1: `R CMD check` status OK, 98.1% coverage, and 600 of 600 random comparisons agreed with the `changepoint` package. Of the 28 main tests, 26 failed on the original code.

**Phase 2.** Everything in the architecture table, with tests, documentation and calibration.

### Decisions and reasons

| Decision | Reason |
|---|---|
| `w` is deprecated and ignored | It forced a changepoint about every `w` points |
| Prune with `F(s) + C + p(s) > F(t) + p(t)`, delayed by the minimum segment length | Proven in `MATHEMATICAL_METHODOLOGY.md` §3; checked exhaustively |
| No pruning for user-supplied costs | The required property is unknown |
| Gaussian cost adds a relative variance floor instead of truncating | Keeps the pruning condition and unit independence |
| Penalty `multiplier * sigma^2 * log n`; 2.5 for the mean cost, 3 for Gaussian with minimum length 5 | Simulation, §6 |
| Alignment penalty: capped distance to the **nearest** guide changepoint | The original charged aligned changepoints; the cap lets cancelling changes survive |
| Inheritance restricts candidates inside the optimisation | As in the proposal; replaces a non-monotone filter |
| Default strategy is `"independent"` | No evidence yet that hierarchical strategies help |
| ARIMA is the default; GM(1,1) and XGBoost are optional; `xgboost` is in Suggests | Reliability; user accepted this |
| XGBoost uses `tree_method = "exact"` | Histogram splits lie on observed values, so 9.999 was not treated like 10 |
| MinT uses `y - W C'(C W C')^{-1} C y` | Avoids inverting `W` |
| MinT residuals only from after each last changepoint; correlations from common rows | Avoids contamination by old regimes. The benefit is **not evaluated** |
| MinT and WLS-variance refuse XGBoost | Its in-sample residuals are near 0 and misleading |
| Structured regularization uses AR models only | Gives an exact linear solution |
| One `lambda` chosen for all upper series | Few validation periods; users can supply one per series |

## 5. Status

### Verified

- `R CMD check --as-cran` with PDF manual (R 4.6.2, Linux; remote CRAN lookups off): status OK. Coverage 99.1%; 1198 test expectations.
- Detection, including both hierarchical strategies with every inheritance option: equals exhaustive search on short series. Single-series detection also equals the `changepoint` package.
- Reconciliation: equals the textbook formulas, and `hts` for WLS and MinT.
- `structured_fit()`: coefficients have zero gradient of the documented (convex) objective, with equal and unequal segments; `lambda = 0` equals `lm()`; no effect with common regressors.
- `validate_lambda()` and `rolling_origin()`: equal manual loops and use no future data.
- Seven deliberate errors put into copies of the code were all caught by the tests; the unmodified control passed.

- `detect_cp_coupled()`: no single series can be improved (exhaustive search), and it reached the joint minimum in most tiny two-series problems.

### Phase 3 outcome

Read `SIMULATION_RESULTS.md`. In short: independent detection stays the default; top-down detection helps for changes shared by series; strict inheritance is unsafe; the proposal's model rule did not beat ARIMA; structured regularization did not help once changes were detected.

### Phase 4 outcome

Seat belt data: a change at month 169 (law from month 170) in both front-seat series for penalty multipliers 2 to 6, none in rear passengers. Forecast accuracy was nearly the same with and without changepoints (average MASE 0.78 to 0.80 against 0.80 to 0.81; 12 origins); seasonal ARIMA 0.91.

### Not verified

- CRAN's online incoming checks (name, URLs, DOIs), win-builder, and CI on commits after `d161b7b`.
- Everything listed under "Not studied" in `SIMULATION_RESULTS.md`, including real data.

## 6. Known problems and challenges

1. **Autocorrelation.** With the default penalty, about half of unchanged series give false changepoints at AR(1) coefficient 0.3 and nearly all at 0.6. `cp_penalty(autocorrelation = TRUE)` reduces this to 3% and 5% at n = 200, but finds fewer real changes when correlation is strong. It is not the default.
2. **False-positive rates under independent Gaussian noise**, defaults, 1000 replicates: mean cost 0.104, 0.055, 0.027, 0.007 and Gaussian cost 0.094, 0.035, 0.028, 0.007 at n = 50, 100, 200, 500. Other settings are in `data-raw/penalty_calibration.csv`.
3. By default the detector assumes a constant mean. Use `cost = "trend"` and `period`. With only 4 years of monthly data, adjustment leaves 25% false positives on unchanged series.
4. The tuned multipliers in the detection study (top-down 2.1, coupled 1.75) hold for one hierarchy and length. Hierarchical strategies are too strict at the default multiplier.
5. Estimating the MinT covariance from all segments, each centred, did slightly better than from the last segment. Not offered as an option yet.
6. `structured_fit()` supports autoregressions only, with one validated weight for all upper series.
7. `misalignment_R()` is exported and tested but not used by the detectors.
8. The proposal does not define scenarios A0 to B4; `example_usage.R` uses illustrative jump sizes.
9. On R 4.3.3 the tests pass with `xgboost`, `changepoint` tests skipped, as those packages were not installed there.
10. Pushing from the cloud session works since the user connected GitHub.
11. A stop hook repeatedly asks to re-author commits as Claude and push. This conflicts with the user's instructions; decline briefly.
12. US patent document 12,572,865 describes learning reconciliation separately between change points, close to post-change MinT. Its claims have **not been read**: patent sites are blocked in the cloud environment. Claim no novelty.
13. Some references are cited from memory. Verify them before release.

## 7. Approaches that failed, and why

| Approach | Outcome |
|---|---|
| Fixing only the detector's index error | 0 changepoints became 199 in a 200-point series: pruning, first candidate and window were also wrong |
| Keeping the candidate window | False changepoints at 20, 40, 60, … |
| Pruning without the position penalty | Suboptimal in 5 of 300 cases |
| Proposal's windowed cost (eq. 24–26) | Theorem 1 is false for one series (200 of 200); standard pruning suboptimal in 48 of 1500 |
| Proposal's alignment term (eq. 9) | Rewards extra parent changepoints: {5} became {4, 5, 6} |
| Proposal's level penalty (eq. 14) | Does not adjust for variance; 82–100% false positives with independent series |
| Textbook multiplier 2 with estimated variance | 19% false positives at n = 50 |
| Gaussian cost with minimum length 2 | 41% false positives at n = 50 with multiplier 3 |
| XGBoost default histogram trees | Recursive forecasts broke; see §4 |
| Tuning the original regularization objective | Always gives `lambda = 0`; stopped early on small-scale data |
| Installing packages from CRAN | Blocked by the network; use conda-forge |

One check of the alignment term first showed 251 violations. The error was in the checking script, where `pmin()` lost its length, not in the mathematics.

| Joint fitting with structured regularization, unrestricted | A coefficient above 1 gave errors 2000 times too large; explosive fits are now never chosen |
| MinT when the last segment has one observation | Stopped with an error; residuals now come from all segments |
| `hts` in Suggests | No longer compiles on current Linux, which broke CI; stored values are used |
| Classical decomposition for seasonality | A large change distorts the effects and creates false changepoints (all series at 4 years with a jump of 20) |
| Closures made in a loop without `force()` | Eight methods silently gave identical results |
| Long simulations without a small trial first | Two late failures; run `simulation_forecast.R 2 1` first |

## 8. Environment and commands

Dependencies: Imports `forecast`, `ggplot2`, `stats`; Suggests `changepoint`, `knitr`, `rmarkdown`, `testthat`, `xgboost`; R >= 4.1. Versions used: R 4.6.2, roxygen2 8.1.0, testthat 3.3.2, xgboost 3.4.2.1, changepoint 2.3, forecast 9.1.0. No secrets or keys are used.

The R library lived in a temporary directory and will not exist in a new container. CRAN and Bioconductor were blocked; `conda.anaconda.org` was allowed. To rebuild (about 1 minute), with `$T` a temporary directory:

```bash
cd "$T"
curl -sSL https://conda.anaconda.org/conda-forge/linux-64/current_repodata.json -o cr.json
F=$(grep -o '"micromamba-2[^"]*tar.bz2"' cr.json | sort -Vu | tail -1 | tr -d '"')
curl -sSLO "https://conda.anaconda.org/conda-forge/linux-64/$F" && tar xjf "$F" bin/micromamba
export SSL_CERT_FILE=/root/.ccr/ca-bundle.crt MAMBA_ROOT_PREFIX="$T/root"
./bin/micromamba create -y -n r -c conda-forge r-base r-xgboost r-changepoint r-forecast \
  r-ggplot2 r-testthat r-knitr r-rmarkdown r-roxygen2 r-covr pandoc
export PATH="$T/root/envs/r/bin:$PATH"
```

Regenerate documentation, from the repository root:

```bash
Rscript -e 'roxygen2::roxygenise(load_code = "source")'
```

Check a copy, so that build files stay out of the repository (committed files only):

```bash
mkdir -p "$T/chk" && git archive --prefix=hierCP/ HEAD | tar x -C "$T/chk" && cd "$T/chk"
R CMD build hierCP
LC_ALL=C.UTF-8 _R_CHECK_FORCE_SUGGESTS_=false NOT_CRAN=true R CMD check --no-manual hierCP_*.tar.gz
```

`LC_ALL=C.UTF-8` avoids a false locale warning; `NOT_CRAN=true` includes the simulation test. Coverage, from a copy: `Rscript -e 'covr::package_coverage()'`. For `--as-cran` without access to CRAN, set `_R_CHECK_CRAN_INCOMING_REMOTE_=FALSE` and `_R_CHECK_SYSTEM_CLOCK_=false`.

Commit identity, needed again in a fresh clone:

```bash
git config user.name "Benedict Debrah" && git config user.email "benedictdebrah.o@gmail.com"
```
