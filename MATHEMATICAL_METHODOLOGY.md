# Mathematical methodology

This document separates what the current code computes from what a valid method should compute. Evidence for claims about the code is in [AUDIT.md](AUDIT.md).

References below to "the current code" mean the original code (commit `9d9963a`). Implemented since: §3 (Phase 1); noise-scaled penalties, nearest-distance alignment, structured regularization for autoregressions, WLS and MinT, and training-data scaling of errors (Phase 2). Coupled segmentation (§4.2, with the second alignment term) and a penalty for AR(1) noise (Phase 3). Not implemented: §4.3. Empirical results are in [SIMULATION_RESULTS.md](SIMULATION_RESULTS.md).

Status labels: **[Standard]** established result, cited. **[Derived]** argued here. **[Checked]** also tested numerically during the audit. **[Proposed]** new design, not yet implemented or evaluated.

## 1. Notation

- n time points, m bottom series, N series in total.
- b_t ∈ R^m is the bottom vector. All series are y_t = S b_t, with S (N × m) = [I_m ; H], bottom rows first.
- Series j has changepoints τ_j = {τ_1 < … < τ_k}, where τ is the **last index of a segment**. Set τ_0 = 0 and τ_{k+1} = n.
- C(s, t) is the cost of the segment x_{s+1}, …, x_t.

## 2. Single-series segmentation

**Model.** x_t = μ_i + ε_t for τ_{i−1} < t ≤ τ_i, with independent errors of variance σ².

**Objective.** Minimise over τ:

    Σ_i C(τ_{i-1}, τ_i) + β |τ|

**Costs.**

| Change in | C(s, t) | Minimum segment length |
|---|---|---|
| Mean, σ² known | SSE / σ² | 1 |
| Mean and variance | (t−s) log(SSE / (t−s)) | at least 2; larger is safer |

The variance must use divisor t−s (maximum likelihood). The code's uncached version uses t−s−1, which is a different criterion.

**Penalty.** Raw SSE has units of data², so β must scale with σ². The code uses `log(n)` with raw SSE, so its results depend on measurement units. A usual choice is β = 2σ² log n, or equivalently 2 log n with cost SSE/σ². In the audit simulation at unit variance, n = 200, `log n` gave at least one false changepoint in 78% of null series and `2 log n` in 3.5%. **[Checked]**

σ should be estimated robustly to mean shifts, for example from the MAD of first differences divided by √2. This assumes independence. Under positive autocorrelation it underestimates the long-run variance, so either the penalty must be inflated or the dependence modelled.

## 3. Optimal partitioning and PELT

### 3.1 Recursion

    F(0) = −β
    F(t) = min over 0 ≤ s < t of { F(s) + C(s, t) + β }

This is exact in O(n²) (Jackson et al., 2005). **[Standard]**

The code stores F(0) in `F[1]` but reads F(s) from `F[s]`, so F(0) is never read and all values become infinite.

### 3.2 Valid pruning

If some K satisfies, for all s < t < T,

    C(s, t) + C(t, T) + K ≤ C(s, T)

then s can be discarded for all future T once

    F(s) + C(s, t) + K ≥ F(t)

(Killick, Fearnhead and Eckley, 2012.) **[Standard]** For both costs above K = 0, because fitting separate parameters cannot increase the minimised cost. **[Derived]**

*Why the code's rule is invalid.* It keeps s only if F(s) + C(s,t) + β < F(t). But F(t) = min_s{F(s) + C(s,t) + β}, so the inequality is never true. The added β belongs to the recursion, not to the pruning test. **[Checked]**

*Minimum segment length ℓ.* A new candidate t may not start a feasible segment until t + ℓ. Pruning justified by t must be delayed accordingly; applying it immediately can lose the optimum. **[Derived]**

*Candidate caps.* Keeping only the latest w candidates imposes a maximum segment length of w. It is not an approximation that preserves the optimum.

*Cost.* Pruning gives expected linear time under conditions including a number of changes that grows with n. With few changes it stays close to quadratic. **[Standard]**

### 3.3 Position-dependent penalties

Suppose a changepoint at s costs an extra p(s) ≥ 0, with p(0) = 0:

    F(t) = min_s { F(s) + C(s, t) + β + p(s) }

Choosing t later incurs p(t), so the test must become: discard s if

    F(s) + C(s, t) + p(s) ≥ F(t) + p(t)

*Proof.* For any T > t, the value via s is F(s) + C(s,T) + β + p(s) ≥ F(s) + C(s,t) + C(t,T) + β + p(s) ≥ F(t) + p(t) + C(t,T) + β, the value via t. ∎ **[Derived]** **[Checked]**: ignoring p gave suboptimal results in 5 of 300 random cases; this rule in 0 of 300.

## 4. Sharing information across the hierarchy

### 4.1 A fact that constrains every design

The upper series are exact sums of the bottoms. If bottom means jump by δ_t, the jumps in all series are S δ_t. So:

- Aggregates contain **no information beyond** the full bottom panel. Treating all N series as independent evidence counts the same data repeatedly.
- Aggregation can help or hurt a univariate detector. For m independent unit-variance bottoms with equal jumps δ, the aggregate signal-to-noise ratio is mδ/√m = √m δ. For opposite jumps it can be 0.

This rules out universal claims for either top-down or bottom-up, and suggests what hierarchical structure really supplies: *prior knowledge about which series change together*.

### 4.2 Coupled segmentation

Define one objective over all series, with E the parent–child edges:

    J(τ) = Σ_j { Σ_i C_j(segment i) / σ_j² + β_j |τ_j| }
           + η Σ_{(c,p) ∈ E} Σ_{t ∈ τ_c} min{ D, dist(t, τ_p) }

where dist(t, τ_p) is the distance to the nearest parent changepoint and is ∞ when τ_p is empty.

- η = 0 gives independent detection. Larger η favours alignment.
- D caps the penalty, so a strong child-only change (such as one that cancels in the parent) survives at bounded cost.
- After reviewing the proposal, a second term is recommended: each parent change should be near a change in at least one child ([PROPOSAL_REVIEW.md](PROPOSAL_REVIEW.md) §5.1). Updates stay exact.
- It replaces both the reversed penalty and the ad hoc filter in the current code.

**Block updates are exact.** Fix all series except j.

- *Terms from j to its parents* are position penalties p(t) = η Σ_p min{D, dist(t, τ_p)}, handled by §3.3.
- *Terms from j's children to j* are additive over the segments of j. A child changepoint c in (s, t] contributes η min{D, c − s, t − c}, with the distance to a series end (0 or n) taken as ∞. This term also satisfies the K = 0 condition, since shortening a segment can only bring its ends nearer. **[Derived]**

So each update is an exact PELT problem. **[Checked]** For n = 10, the pruned algorithm matched exhaustive enumeration of all segmentations in 150 of 150 random cases, for each of the two term types separately. All superadditivity checks passed.

Cycling through the series never increases J, and there are finitely many segmentations, so with a consistent tie rule the procedure terminates. It reaches a **blockwise** minimum, which need not be global; multiple starts (independent, top-down, bottom-up) should be compared by J.

**Caveats.** Because of §4.1, J is a penalised criterion, not a likelihood: the data terms overlap. Choice of η, D and β_j needs calibration by simulation. In simulations it beat independent detection only for shared changes.

### 4.3 Bottom-panel alternative **[Proposed]**

Model only the bottom vector, b_t ~ N(μ_i, Σ), and penalise each change time by α plus γ per affected series, or by affected subtree. This respects §4.1, can pool weak shared changes, and derives upper-level changes from S δ. It is statistically cleaner but computationally harder, because the affected subset may differ at each change.

Related published work includes sparse projection (Wang and Samworth, 2018) and subset-based penalised costs (Tickle, Eckley and Fearnhead; Fisch, Eckley and Fearnhead, 2022). A simple version in which all series change together is a multivariate PELT problem and makes a useful baseline.

### 4.4 Related work and novelty

A few web searches (December 2026; abstracts and search extracts only) gave the following. This is **not** a systematic review.

| Work | Overlap |
|---|---|
| US patent document 12,572,865, "Automatic and dynamic adaptation of hierarchical reconciliation for time series forecasting" | Its description covers detecting change points, or taking them from domain knowledge, and learning a reconciliation matrix for each period between them, optionally regularised across periods. This is close to estimating the MinT covariance after the last change. **Its claims were not read** (the patent sites were not reachable) |
| Scalable dynamic forecast reconciliation, arXiv 2409.12856 | Covariances that change over time in reconciliation |
| Lee and co-authors on forecast combination under structural breaks, arXiv 2209.01697 | Separate precision matrices by regime, for combination, not hierarchies |
| Detection in panel data, arXiv 1609.06805 | Series may share changepoints but need not |
| DeCAFS, Romano et al. (2022); AR1Seg, Chakar et al. (2017) | Changepoints with AR(1) noise. DeCAFS also estimates noise parameters from differences at several lags. The penalty in this package is a simpler correction, not a new method |

No source was found that combines *detection coupled across an aggregation hierarchy* with reconciliation. That absence, from a brief search, does not support a claim of novelty. Post-change covariance estimation should be presented as an evaluation, not an invention, until the patent and the literature have been reviewed properly, if necessary with legal advice.

## 5. Base forecasts

**Last-regime forecasting.** Given τ, fit only to x_{τ_k+1}, …, x_n. This reduces bias when old regimes are irrelevant and raises variance because fewer points remain. The gain is not guaranteed, particularly when changes are small or falsely detected.

**GM(1,1).** Let X(k) = Σ_{i≤k} x(i) and z(k) = ½{X(k) + X(k−1)}. Fit x(k) = −a z(k) + b by least squares, k = 2..n. Then

    X̂(k+1) = (x(1) − b/a) e^{−ak} + b/a
    x̂(n+i) = X̂(n+i) − X̂(n+i−1),   i = 1..h

Equivalently x̂(n+i) = (x(1) − b/a)(1 − e^a) e^{−a(n+i−1)}. As a → 0 this tends to b. **[Derived]**

The code subtracts b/a instead of adding it (harmless after differencing, except at the first step, where the terms do not match) and starts the exponent one step early. The model presumes positive, near-exponential data.

**Autoregressive trees.** With features (x_{t−1}, …, x_{t−p}), recursive prediction must supply features in the same order. The code reverses them. Trees also cannot extrapolate beyond the training range, so trending series need differencing or detrending.

## 6. Structured regularization

**What the code does.** For fixed Λ = diag(λ) ≥ 0 it returns

    b* = argmin_b  w_B ||b − b̂||² + w_U b' H' Λ H b
       = w_B (w_B I + w_U H' Λ H)^{-1} b̂

This is a valid ridge problem that shrinks aggregates to **zero**. **[Checked]** λ is then chosen to minimise Σ_h ŷ_U' Λ ŷ_U, which is linear and non-decreasing in λ, so λ = 0 is optimal and the method vanishes. **[Derived]**

**Replacement A: reconciliation form [Proposed].** Shrink towards upper-level base forecasts ŷ_U:

    b* = argmin_b  (b − b̂)' W_B^{-1} (b − b̂) + (H b − ŷ_U)' Λ (H b − ŷ_U)
       = (W_B^{-1} + H'ΛH)^{-1} (W_B^{-1} b̂ + H'Λ ŷ_U)

Λ = 0 gives bottom-up. W_B = I with Λ = I gives OLS, and more generally Λ = W_U^{-1} gives GLS reconciliation with block-diagonal W. **[Derived]** The regularization thereby becomes an interpretable path from bottom-up to standard reconciliation.

**Replacement B: estimation form.** Add upper-level error terms while fitting the bottom model:

    min_θ  Σ_t { ||b_t − b̂_t(θ)||² + Σ_i λ_i (y_{U,i,t} − h_i' b̂_t(θ))² }

This is eq. 35 of the original proposal, which follows Shiratori et al. (2020). It equals generalised least squares with weight Q = I + H' diag(λ) H, and has no effect when all bottom models are linear with separate parameters and share the same regressors ([PROPOSAL_REVIEW.md](PROPOSAL_REVIEW.md) §3.6).

**Choosing λ.** Minimise rolling-origin validation error, with the scale normalised by series variance. Changepoints must be re-estimated inside each training window; otherwise future information leaks.

## 7. Reconciliation

Given base forecasts ŷ for **all** N series, linear reconciliation is ỹ = S G ŷ. Forecasts unbiased before reconciliation stay unbiased if G S = I (equivalently S G S = S). **[Standard]**

    G = (S' W^{-1} S)^{-1} S' W^{-1}

| Method | W |
|---|---|
| OLS | I |
| WLS, structural | diag(S 1) |
| WLS, variance | diag of residual variances |
| MinT | full one-step residual covariance, usually shrunk |

Bottom-up is G = [I_m 0]. MinT minimises the trace of the reconciled error covariance (Wickramasuriya, Athanasopoulos and Hyndman, 2019).

The code always returns S b̂. Substituting G = S⁺ would not alter that: S S⁺ S b̂ = S b̂. OLS needs independent upper-level base forecasts as input.

**Numerics.** Avoid forming inverses. Use Cholesky or QR, or the equivalent form that inverts an (N−m) × (N−m) matrix. Judge coherence by relative error.

**Changepoints and W.** Residuals from before a change can distort W. Using post-change residuals is natural but leaves fewer of them, so shrinkage matters more. This interaction is the most distinctive research question for this package. **[Proposed]**

## 8. Evaluation

**Detection.** Location error (Hausdorff), precision and recall within a stated tolerance, number of changes, and false-positive rate under no change. A detector must be evaluated under both null and alternative; "no false positives" alone is passed by one that never detects.

**Forecasts.** Scale errors by the *training* series:

    MASE  = mean|e| / q,        RMSSE = sqrt( mean(e²) / q₂ ),   AMSE = |mean(e)| / q
    q  = mean |x_t − x_{t−s}|,  q₂ = mean (x_t − x_{t−s})²   over training t

AMSE measures bias, not accuracy.

**Design.** Compare against: no changepoints, true changepoints (oracle), independent detection, and standard reconciliation without changepoints. Hold the base model fixed, so gains can be attributed to detection. Report Monte Carlo standard errors.

## 9. References

The bibliographic details of entries marked † were checked by web search, mostly against abstracts or library records; the full papers were not all read.

- † Jackson, B., Scargle, J. D. et al. (2005). [An algorithm for optimal partitioning of data on an interval](https://arxiv.org/abs/math/0309285). *IEEE Signal Processing Letters*, 12(2), 105–108.
- † Killick, R., Fearnhead, P. and Eckley, I. A. (2012). [Optimal detection of changepoints with a linear computational cost](https://arxiv.org/abs/1101.1438v3). *JASA*, 107(500), 1590–1598.
- † Wang, T. and Samworth, R. J. (2018). [High dimensional change point estimation via sparse projection](https://arxiv.org/pdf/1606.06246). *JRSS B*, 80, 57–83.
- † Fisch, A., Eckley, I. A. and Fearnhead, P. (2022). [Subset multivariate collective and point anomaly detection](https://arxiv.org/abs/1909.01691). *JCGS*, 31(2), 574–585.
- † Tickle, S. O., Eckley, I. A. and Fearnhead, P. (2021). [A computationally efficient, high-dimensional multiple changepoint procedure with application to global terrorism incidence](https://arxiv.org/abs/2011.03599). *JRSS A*, 184(4), 1303–1325.
- † Hyndman, R. J., Ahmed, R. A., Athanasopoulos, G. and Shang, H. L. (2011). [Optimal combination forecasts for hierarchical time series](https://robjhyndman.com/publications/hierarchical/). *Computational Statistics & Data Analysis*, 55(9), 2579–2589.
- † Wickramasuriya, S. L., Athanasopoulos, G. and Hyndman, R. J. (2019). [Optimal forecast reconciliation … through trace minimization](https://econpapers.repec.org/RePEc:taf:jnlasa:v:114:y:2019:i:526:p:804-819). *JASA*, 114(526), 804–819.
- † Shiratori, T., Kobayashi, K. and Takano, Y. (2020). [Prediction of hierarchical time series using structured regularization …](https://pmc.ncbi.nlm.nih.gov/articles/PMC7660543). *PLoS ONE*, 15(11), e0242099.
- † Athanasopoulos, G. and Kourentzes, N. (2023). [On the evaluation of hierarchical forecasts](https://ideas.repec.org/a/eee/intfor/v39y2023i4p1502-1511.html). *International Journal of Forecasting*, 39(4), 1502–1511.
- † [US patent document 12572865](https://image-ppubs.uspto.gov/dirsearch-public/print/downloadPdf/12572865), on adapting hierarchical reconciliation.
- † Romano, G., Rigaill, G., Runge, V. and Fearnhead, P. (2022). [Detecting abrupt changes in the presence of local fluctuations and autocorrelated noise](https://arxiv.org/abs/2005.01379). *JASA*, 117(540), 2147–2162.
- † Chakar, S., Lebarbier, E., Lévy-Leduc, C. and Robin, S. (2017). [A robust approach for estimating change-points in the mean of an AR(1) process](https://arxiv.org/abs/1403.1958). *Bernoulli*, 23(2), 1408–1447.
- † Deng, J.-L. (1982). Control problems of grey systems. *Systems & Control Letters*, 1(5), 288–294. doi:10.1016/S0167-6911(82)80025-X
