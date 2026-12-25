# Next steps

In priority order. Background: [PROJECT_STATE.md](PROJECT_STATE.md). Follow `CLAUDE.md`: commit locally as Benedict Debrah, do not push without approval.

Phases 0 to 3 are complete. Set the git identity and rebuild the R environment (PROJECT_STATE §8) before coding.

## 1. Ask the user

- Permission to push, if the remote branch is behind. Then check CI on all five configurations.
- To read the claims of US patent document 12,572,865 before describing post-change reconciliation as new.
- Approval for Phase 4.
- Whether the Eastern Region electricity data can be shared, and under what terms. It needs methods for seasonality first.
- Whether a longer proposal exists that defines scenarios A0–B4.

## 2. Phase 4 (needs approval)

1. Trend and seasonality: remove them before detection, or model them. Required for the electricity data.
2. Case study with rolling-origin evaluation.
3. Vignettes on detection, reconciliation and evaluation; pkgdown site.

## 3. Research options

- Repeat the simulations for larger hierarchies, other lengths and several changes.
- Offer MinT residuals from all segments as an option, if it holds up there.
- Bottom-panel model with subset penalties (`MATHEMATICAL_METHODOLOGY.md` §4.3): the "all change together" baseline was far more powerful for shared changes, so this is the most promising direction.
- Systematic literature and patent review.

## 4. Phase 5

`--as-cran` on all platforms, win-builder, spelling and URL checks, verify references, submission.
