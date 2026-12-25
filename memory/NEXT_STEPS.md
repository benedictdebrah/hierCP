# Next steps

In priority order. Background: [PROJECT_STATE.md](PROJECT_STATE.md). Follow `CLAUDE.md`: commit locally as Benedict Debrah, do not push without approval.

Phases 0 to 4 are complete; Phase 5 is in progress. Set the git identity and rebuild the R environment (PROJECT_STATE §8) before coding.

## 1. Ask the user

- Permission to push, if the remote branch is behind. Then check CI on all five configurations.
- To read the claims of US patent document 12,572,865 before describing post-change reconciliation as new.
- Whether the Eastern Region electricity data can be shared, and under what terms.
- Whether to publish the pkgdown site (it would be public).
- Whether a longer proposal exists that defines scenarios A0–B4.

## 2. Phase 5: CRAN

Done: version 0.2.0, `URL`/`BugReports`, references checked with DOIs, spelling word list, `cran-comments.md`, `--as-cran` with manual.

Left, in this order; steps 2 to 4 are for the maintainer:

1. CI passes on all five configurations.
2. Merge the branch into `main`. README links point to files on `main` and are broken until then.
3. Upload the package to win-builder (R-devel) and act on the emailed report. This also checks URLs and DOIs online.
4. Confirm that the name `hierCP` is free on CRAN (a web search found no such package), complete `cran-comments.md`, submit, and confirm by email.

## 3. Research options

- Repeat the simulations for larger hierarchies, other lengths and several changes.
- Offer MinT residuals from all segments as an option, if it holds up there.
- Bottom-panel model with subset penalties (`MATHEMATICAL_METHODOLOGY.md` §4.3): the "all change together" baseline was far more powerful for shared changes, so this is the most promising direction.
- Systematic literature and patent review.
- Seasonal patterns that change or grow with the level.
