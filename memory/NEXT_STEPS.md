# Next steps

In priority order. Background: [PROJECT_STATE.md](PROJECT_STATE.md). Follow `CLAUDE.md`: commit locally as Benedict Debrah, do not push.

## 0. Before coding

1. Confirm that the "WIP Phase 2" commit is present; otherwise restore the bundle (PROJECT_STATE §8).
2. Set the git identity and rebuild the R environment (same section).
3. Run the tests. Expect 6 failing tests, listed in PROJECT_STATE §5.

## 1. Finish Phase 2 (approved)

### 1a. Update the 6 outdated tests

- Pass `beta` with user-supplied costs, and add a test that omitting it is an error.
- Metrics: supply `train`; check against hand-computed values; missing `train` is an error.
- Pipeline: use an option that is really unknown, such as `"nonsense"`; replace the `betas` error test by one showing that `betas` works with every strategy and a wrong length is an error.
- Replace both `structured_fit` tests by those in 1b. These changes follow interface changes; do not weaken any test just to make it pass.

### 1b. Add tests against independent answers

| Function | Test |
|---|---|
| `structured_fit()` | Coefficients minimise the stated objective (compare `optim()`), with equal **and unequal** segment starts; `lambda = 0` equals separate least squares; no effect with `order = 0` and common segments; an effect with own lags; result scales with units; constant and very short segments; hierarchy without upper series |
| `validate_lambda()` | Changing data after an origin does not alter that origin's fit; too-short data warn and give 0 |
| Hierarchical detection | Equals `brute_force()` with the stated penalty; aligned changepoints cost 0; `"strict"` and `"soft"` respect their sets; empty guide; cancelling opposite changes are kept with `"none"`; `eta = 0` equals independent detection |
| `get_parent_child_map()` | The unbalanced hierarchy of proposal eq. 1, and a grouped structure with two parents |
| `new_hierarchy()` | Rejects reversed `S`, bad levels, duplicate names |
| `reconcile_forecasts()` | Equals the explicit `S (S'W^-1 S)^-1 S'W^-1` formula for each `W`; `wls` and `mint` against `hts` (add to Suggests, with `skip_if_not_installed`, or store reference values); missing residuals; fewer than 4 common rows; perfectly fitted series; coherent input unchanged |
| `cp_penalty()`, `noise_variance()` | Scale with the square of units; robust to one jump; rounded and constant data; false-positive rate within a generous bound under a fixed seed |
| `sim_hier_data()` | `seed` is reproducible and restores the RNG, including when none existed; replicates differ without it; exact means with `noise = 0`; cancelled changes absent from `cps`; empirical `rho` and `phi` |
| `cp_accuracy()` | Duplicates near one change count once; empty sets |
| `rolling_origin()` | Errors equal a manual loop; changing future data does not change earlier forecasts |
| Base-model residuals | Correct length and alignment; GM(1,1) fitted values |

### 1c. Clean up

- Drop the unused `utils` import from `DESCRIPTION`; it causes the check NOTE.
- Add `^CLAUDE\.md$` and `^memory$` to `.Rbuildignore`.
- Check that `misalignment_R()` is still wanted: it is exported but no longer used.
- Update the package `Description` (WLS and MinT now exist).
- Fix `res$yhatB` in `test_functions.R`; give A1–A3 and B1–B4 in `example_usage.R` distinct `jumps`, with opposite signs in B1; remove statements that MinT is missing.

### 1d. Documentation

- `NEWS.md`: record all Phase 2 interface changes and remove the resolved "known limitations".
- `README.md` and vignette: default penalties no longer need a manual `betas`; show MinT, `rolling_origin()` and the autocorrelation warning.
- `DEVELOPMENT_PLAN.md`: update status. `AUDIT.md` describes the original code; leave its findings.
- Save the penalty calibration as a script in `data-raw/`, running `cp_penalty()` itself, and correct the figures in its help page if they differ.

### 1e. Finish

- `R CMD check` status OK; coverage at least 90%; run on a second R version if available.
- Commit locally, summarise for the user including what remains unproven, and send a new bundle.

## 2. Ask the user

- When to push. GitHub access must be fixed first (PROJECT_STATE §6, item 10). After pushing, look at the CI results.
- Approval for Phase 3.
- Whether a longer proposal exists that defines scenarios A0–B4.
- Whether the Eastern Region electricity data can be shared, and under what terms.

## 3. Phase 3 (needs approval)

1. Coupled hierarchical objective with both alignment terms (`PROPOSAL_REVIEW.md` §5.1). Block updates are exact; the scratch check matched exhaustive search in 100 of 100 cases.
2. Penalty calibration under autocorrelation, for example using the long-run variance. High practical importance.
3. Simulation study: detector x base model x reconciliation, with oracle changepoints and no-changepoint controls, Monte Carlo standard errors, cancelling and weak shared changes.
4. Post-change covariance for MinT: the strongest candidate contribution.
5. Research gate: make a hierarchical method the default only if it beats independent detection; report the result either way.
6. Literature and patent review before any novelty claim.

## 4. Later

Phase 4: vignettes, pkgdown, case study. Phase 5: `--as-cran` on all platforms, win-builder, spelling and URL checks, submission.
