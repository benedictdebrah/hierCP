# Project state

Written 25 December 2026, part-way through Phase 2. Next actions: [NEXT_STEPS.md](NEXT_STEPS.md).

## 0. Read this first

- Branch `claude/amazing-allen-7ci0aq`. **Nothing has been pushed**, so GitHub has only the original code (`9d9963a`). If a new session's checkout has no `CLAUDE.md`, the work is missing: restore it from the bundle the user was sent (§8).
- Phases 0 and 1 are complete and checked. **Phase 2 code is written but unfinished**: it is in the commit titled "WIP Phase 2", has 6 failing old tests, and most of it has no new tests.
- The user approved Phase 2 ("commit and start phase 2"), then asked for this handoff. Phase 3 is not approved.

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

| File in `R/` | Contents | Phase 2 state |
|---|---|---|
| `window_partition.R` | `detect_cp_window()`: exact PELT (`pelt`), exact solution with at most `max_cp` changes (`segment_neighbourhood`), position penalties, minimum segment length | Default penalty and Gaussian minimum length changed |
| `costs.R` | Segment costs, `misalignment_R()` | Unchanged since Phase 1 |
| `penalty.R` | `noise_variance()`, `cp_penalty()` | **New** |
| `detect_independent.R` | `detect_cp_independent()`, `series_penalties()` | Changed |
| `detect_topdown.R` | `detect_cp_topdown()`, shared engine `detect_sequential()`, `alignment_penalty()` | Rewritten |
| `detect_bottomup.R` | `detect_cp_bottomup()` | Rewritten |
| `hierarchy.R` | `new_hierarchy()` (now validates), `H_from_S()`, `get_parent_child_map()` (now supports unbalanced trees) | Rewritten |
| `reconcile.R` | `reconcile()`, `reconcile_ols()`, `reconcile_forecasts()` (bu, ols, wls_struct, wls_var, mint_shrink), `coherence_ok()` (relative tolerance) | **New** |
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
| `NEWS.md` | Changes for users; **Phase 1 only so far** |
| `README.md`, `vignettes/hierarchical-changepoints.Rmd` | Rewritten in Phase 1; now partly outdated |
| `inst/CITATION` | Package and Akuffo citation |
| `LICENSE`, `LICENSE.md` | CRAN stub and full MIT text (merge conflict resolved) |
| `DESCRIPTION`, `NAMESPACE`, `man/` | Version 0.1.0.9000; generated documentation |
| `.github/workflows/R-CMD-check.yaml` | CI for 5 configurations; **never run** |
| `.Rbuildignore` | Excludes development files |
| `tests/testthat.R`, `tests/testthat/` | `helper-reference.R` (exhaustive search), `test_detect`, `test_forecast`, `test_gm11`, `test_misc`, `test_pipeline`, `test_reconcile` |
| `example_usage.R`, `test_functions.R` | Original scripts, minimally updated |
| `CLAUDE.md`, `memory/` | Instructions and this handoff |

Removed: `R/forecast_and_reconcile.R` (duplicated or unused functions). Untracked but still on disk: `.RData`, `.Rhistory`, `.Rproj.user/`.

## 4. Completed work

**Audit.** Main findings: the original detector always returned nothing; the pipeline discarded its own results; "OLS" was bottom-up; GM(1,1) and XGBoost forecasts were wrong; the tuning objective was degenerate.

**Phase 0.** Licence, test runner, CI file, generated documentation, dependency cleanup, untracked local files.

**Phase 1.** Exact detector, valid pruning, stable Gaussian cost, pipeline fixed, GM(1,1), XGBoost lag order, OLS. At the end of Phase 1: `R CMD check` status OK, 98.1% coverage, and 600 of 600 random comparisons agreed with the `changepoint` package. Of the 28 main tests, 26 failed on the original code.

**Phase 2 so far.** Code for everything in the architecture table.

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

- Phase 1 behaviour, as above.
- `reconcile_forecasts()` `"mint_shrink"` and `"wls_var"` match the `hts` package to 4e-15 in 30 random cases (scratch script; **not yet a package test**).
- All seven `reconciliation` options run on one simulated example.
- The vignette builds and all help examples run with the Phase 2 code.
- `example_usage.R` runs, and its two "no false positives" checks now pass.

### Not yet verified (written, never tested against an independent answer)

- `structured_fit()`, including its claimed no-effect case, unequal segment starts and `validate_lambda()`.
- `detect_cp_topdown()` and `detect_cp_bottomup()` with the new penalty and inheritance options.
- `get_parent_child_map()` on unbalanced and grouped structures.
- `cp_accuracy()`, `rolling_origin()`, the new `sim_hier_data()` options, and new input checks.
- Residuals from the GM(1,1) and ARIMA paths.
- Default penalties as shipped: the simulation used the same formula in a scratch script, not `cp_penalty()` itself.

### Test and check status at this handoff

535 expectations pass in 34 tests; 6 tests fail, giving `R CMD check` 1 ERROR and 1 NOTE. The failures come from tests written for the old interface:

| Test | Cause |
|---|---|
| `test_detect.R`: user-supplied cost | `beta` is now required for such costs |
| `test_misc.R`: error metrics | `train` is now required |
| `test_misc.R`: argument checks | `structured_fit()` interface changed; user-supplied cost needs `beta` |
| `test_pipeline.R`: unknown options (2 expectations) | `"mint"` is now valid; `betas` now works with every strategy |
| `test_reconcile.R`: two `structured_fit` tests | The old shrinkage objective and `yhatB`, `tune` arguments are gone |

The NOTE is the unused `utils` import in `DESCRIPTION`: `utils::tail` is no longer called.

## 6. Known problems and challenges

1. **Autocorrelation.** With AR(1) noise, the default detector is unusable: at multiplier 2, false-positive rates were 0.69 to 0.88 for coefficient 0.3 and 0.97 to 1.00 for 0.6. Real data, including the intended electricity data, will be affected. Planned for Phase 3.
2. **False-positive rates under independent Gaussian noise** (300 replicates, estimated variance):

   | n | multiplier 2 | 2.5 (default) | 3 |
   |---|---|---|---|
   | 50 | 0.187 | 0.107 | 0.063 |
   | 100 | 0.137 | 0.063 | 0.020 |
   | 200 | 0.070 | 0.023 | 0.000 |
   | 500 | 0.020 | 0.003 | 0.003 |

   Gaussian cost, multiplier 3, minimum length 5: 0.097 at n = 50, 0.013 at n = 200.
3. The detector models a constant mean (and variance). Trend and seasonality produce false changepoints.
4. No evidence that hierarchical detection, structured regularization or post-change MinT improves forecasts. Do not claim it.
5. Hierarchical strategies are sequential: guide errors are not revised. The coupled objective of `PROPOSAL_REVIEW.md` §5.1 is Phase 3.
6. `fit_forecast()` lost `weights` and `tune_lambda`, and its result has `base` instead of `yhatB` and `yhatB_star`. `test_functions.R` still prints `res$yhatB`, which is now `NULL`.
7. `example_usage.R`: scenarios A1, A2 and A3 still use the same settings and no explicit jump sizes, so their titles are misleading.
8. `reconcile_ols()` is documented; MinT still appears as "not implemented" in the README and in `example_usage.R`.
9. Not tested: Windows, macOS, R-devel, CRAN incoming checks. R 4.3.3 passed the Phase 1 tests with `xgboost` and `changepoint` tests skipped.
10. **Pushing failed** with HTTP 403: Claude lacks GitHub access to `benedictdebrah/hierCP`. The user must connect GitHub at https://claude.ai/connect-github and have the Claude GitHub App installed on the repository.
11. A stop hook repeatedly asks to re-author commits as Claude and push. This conflicts with the user's instructions; decline briefly.
12. A brief search found US patent document 12572865 on adapting reconciliation between change points. Do a proper literature and patent review before claiming novelty.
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

## 8. Environment and commands

Dependencies: Imports `forecast`, `ggplot2`, `stats`, `utils`; Suggests `changepoint`, `knitr`, `rmarkdown`, `testthat`, `xgboost`; R >= 4.1. Versions used: R 4.6.2, roxygen2 8.1.0, testthat 3.3.2, xgboost 3.4.2.1, changepoint 2.3, forecast 9.1.0. No secrets or keys are used.

The R library lived in a temporary directory and will not exist in a new container. CRAN and Bioconductor were blocked; `conda.anaconda.org` was allowed. To rebuild (about 1 minute), with `$T` a temporary directory:

```bash
cd "$T"
curl -sSL https://conda.anaconda.org/conda-forge/linux-64/current_repodata.json -o cr.json
F=$(grep -o '"micromamba-2[^"]*tar.bz2"' cr.json | sort -Vu | tail -1 | tr -d '"')
curl -sSLO "https://conda.anaconda.org/conda-forge/linux-64/$F" && tar xjf "$F" bin/micromamba
export SSL_CERT_FILE=/root/.ccr/ca-bundle.crt MAMBA_ROOT_PREFIX="$T/root"
./bin/micromamba create -y -n r -c conda-forge r-base r-xgboost r-changepoint r-forecast \
  r-ggplot2 r-testthat r-knitr r-rmarkdown r-roxygen2 r-covr r-hts pandoc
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
LC_ALL=C.UTF-8 _R_CHECK_FORCE_SUGGESTS_=false R CMD check --no-manual hierCP_*.tar.gz
```

`LC_ALL=C.UTF-8` avoids a false locale warning. Coverage, from a copy: `Rscript -e 'covr::package_coverage()'`. Do not use `--as-cran` offline: its incoming check stops with an error.

Commit identity, needed again in a fresh clone:

```bash
git config user.name "Benedict Debrah" && git config user.email "benedictdebrah.o@gmail.com"
```

Restore the work from the bundle, inside a clone of the repository:

```bash
git fetch /path/to/hierCP-handoff.bundle claude/amazing-allen-7ci0aq && git checkout -B claude/amazing-allen-7ci0aq FETCH_HEAD
```
