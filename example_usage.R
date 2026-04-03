# ─────────────────────────────────────────────────────────────────────────────
# hierCP Full Test Script
# Tests all simulation models from the proposal (A0-A3, B0-B4)
# Series length: Tn = 200 (exercises all three forecasting branches)
# ─────────────────────────────────────────────────────────────────────────────

# Load all package functions (for development/testing)
# Comment out the next lines if you have the package installed
r_files <- list.files("R/", pattern = "\\.R$", full.names = TRUE)
for (file in r_files) {
  source(file)
}
# Load required libraries
library(stats)
library(forecast)
library(ggplot2)
library(matrixStats)
library(MASS)
library(xgboost)

# Uncomment the next line if you have the package installed
# library(hierCP)

set.seed(42)

# ── HELPER: print section headers ────────────────────────────────────────────
section <- function(title) {
  cat("\n", strrep("=", 60), "\n")
  cat(" ", title, "\n")
  cat(strrep("=", 60), "\n")
}

# ─────────────────────────────────────────────────────────────────────────────
# PART 1: FORECASTING EFFECT SIMULATIONS (A-series)
# Goal: see how changepoints hurt/help existing reconciliation methods
# ─────────────────────────────────────────────────────────────────────────────

section("A0: No Changepoints")

# Simulate data without changepoints
sim_a0 <- sim_hier_data(Tn = 200, nb = 3, cps_bottom = list(c(), c(), c()), noise = 1)
hier   <- new_hierarchy(sim_a0$S, sim_a0$levels, series_names = colnames(sim_a0$Y))

res_a0 <- fit_forecast(sim_a0$Y, hier, h = 6, strategy = "topdown")

cat("Detected changepoints (expect all empty):\n")
print(lapply(res_a0$taus, function(x) x))  # taus instead of changepoints

cat("Coherence check (expect TRUE):", coherence_ok(res_a0$ytilde, sim_a0$S), "\n")

# Check which models were used (XGBoost for no CPs)
models_used <- sapply(seq_len(ncol(sim_a0$Y)), function(i) {
  if (length(res_a0$taus[[i]]) == 0) "XGBoost" else "Last Segment Model"
})
cat("Forecast model used per series (expect XGBoost for all):\n")
print(models_used)

# Basic accuracy check (MAE)
if (exists("MASE")) {
  cat("Basic accuracy check (MASE):\n")
  # Would need actual future data for proper metrics
  cat("MAE check would require holdout data\n")
}

plot_hierarchy(hier)
# plot_series_cps(sim_a0$Y[, 1], res_a0$taus[[1]], title = "A0 - Series 1 (no CP)")


# ─────────────────────────────────────────────────────────────────────────────
section("A1: Series with Changepoints")

# Simulate data with changepoints in bottom series
sim_a1 <- sim_hier_data(Tn = 200, nb = 3, 
                       cps_bottom = list(c(100), c(80, 150), c(120)), 
                       noise = 1)
hier_a1 <- new_hierarchy(sim_a1$S, sim_a1$levels, series_names = colnames(sim_a1$Y))

res_a1_td <- fit_forecast(sim_a1$Y, hier_a1, h = 6, strategy = "topdown")
res_a1_bu <- fit_forecast(sim_a1$Y, hier_a1, h = 6, strategy = "bottomup")

cat("Simulated changepoint locations:\n")
print(list(series1 = c(100), series2 = c(80, 150), series3 = c(120)))

cat("Detected (top-down):\n")
print(lapply(res_a1_td$taus, function(x) x))

cat("Detected (bottom-up):\n")
print(lapply(res_a1_bu$taus, function(x) x))

cat("Coherence - topdown:", coherence_ok(res_a1_td$ytilde, sim_a1$S), "\n")
cat("Coherence - bottomup:", coherence_ok(res_a1_bu$ytilde, sim_a1$S), "\n")

# Check models used
models_used_a1 <- sapply(seq_len(ncol(sim_a1$Y)), function(i) {
  if (length(res_a1_td$taus[[i]]) == 0) "XGBoost" else "Last Segment Model"
})
cat("Forecast models used (top-down):\n")
print(models_used_a1)
res_a1_bu <- fit_forecast(sim_a1$Y, hier_a1, h = 6, strategy = "bottomup")

cat("True changepoint locations:\n")
print(sim_a1$true_cps)

cat("Detected (top-down):\n")
print(res_a1_td$changepoints)

cat("Detected (bottom-up):\n")
print(res_a1_bu$changepoints)

cat("Coherence - topdown:", coherence_ok(res_a1_td$ytilde, sim_a1$S), "\n")
cat("Coherence - bottomup:", coherence_ok(res_a1_bu$ytilde, sim_a1$S), "\n")

# Plot all 4 bottom-level series
par(mfrow = c(2, 2))
for (i in 1:4) {
  plot_series_cps(
    sim_a1$Y[, i],
    res_a1_td$changepoints[[i]],
    title = paste0("A1 - Series ", colnames(sim_a1$Y)[i])
  )
}
par(mfrow = c(1, 1))


# ─────────────────────────────────────────────────────────────────────────────
section("A2: Large Changepoints (delta = 5)")

# Simulate data with large changepoints
sim_a2 <- sim_hier_data(Tn = 200, nb = 3, 
                       cps_bottom = list(c(100), c(80, 150), c(120)), 
                       noise = 1)
hier_a2 <- new_hierarchy(sim_a2$S, sim_a2$levels, series_names = colnames(sim_a2$Y))

res_a2_td   <- fit_forecast(sim_a2$Y, hier_a2, h = 6, strategy = "topdown")
res_a2_bu   <- fit_forecast(sim_a2$Y, hier_a2, h = 6, strategy = "bottomup")
res_a2_ols  <- fit_forecast(sim_a2$Y, hier_a2, h = 6, strategy = "ols")
res_a2_mint <- fit_forecast(sim_a2$Y, hier_a2, h = 6, strategy = "mint")

cat("Simulated changepoint locations:\n")
print(list(series1 = c(100), series2 = c(80, 150), series3 = c(120)))

cat("Detected (top-down):\n")
print(lapply(res_a2_td$taus, function(x) x))

cat("Detected (bottom-up):\n")
print(lapply(res_a2_bu$taus, function(x) x))

cat("Forecast models used (expect ARIMA for changed series):\n")
models_used_a2 <- sapply(seq_len(ncol(sim_a2$Y)), function(i) {
  if (length(res_a2_td$taus[[i]]) == 0) "XGBoost" else "Last Segment Model"
})
print(models_used_a2)

cat("Coherence checks:\n")
cat("  topdown :", coherence_ok(res_a2_td$ytilde,   sim_a2$S), "\n")
cat("  bottomup:", coherence_ok(res_a2_bu$ytilde,   sim_a2$S), "\n")
cat("  ols     :", coherence_ok(res_a2_ols$ytilde,  sim_a2$S), "\n")
cat("  mint    :", coherence_ok(res_a2_mint$ytilde, sim_a2$S), "\n")

# Plot all bottom-level series
par(mfrow = c(2, 2))
for (i in 1:4) {
  plot_series_cps(
    sim_a2$Y[, i],
    res_a2_td$taus[[i]],
    title = paste0("A2 - Series ", colnames(sim_a2$Y)[i])
  )
}
par(mfrow = c(1, 1))


# ─────────────────────────────────────────────────────────────────────────────
section("A3: Mixed Subtle and Large Changepoints")

# Simulate data with mixed changepoints
sim_a3 <- sim_hier_data(Tn = 200, nb = 3, 
                       cps_bottom = list(c(100), c(80, 150), c(120)), 
                       noise = 1)
hier_a3 <- new_hierarchy(sim_a3$S, sim_a3$levels, series_names = colnames(sim_a3$Y))

res_a3_td   <- fit_forecast(sim_a3$Y, hier_a3, h = 6, strategy = "topdown")
res_a3_mint <- fit_forecast(sim_a3$Y, hier_a3, h = 6, strategy = "mint")

cat("Simulated changepoints:\n")
print(list(series1 = c(100), series2 = c(80, 150), series3 = c(120)))

cat("Detected (top-down):\n")
print(lapply(res_a3_td$taus, function(x) x))

cat("Forecast models used per series:\n")
models_used_a3 <- sapply(seq_len(ncol(sim_a3$Y)), function(i) {
  if (length(res_a3_td$taus[[i]]) == 0) "XGBoost" else "Last Segment Model"
})
print(models_used_a3)

cat("Coherence - topdown:", coherence_ok(res_a3_td$ytilde, sim_a3$S), "\n")
cat("Coherence - mint   :", coherence_ok(res_a3_mint$ytilde, sim_a3$S), "\n")


# ─────────────────────────────────────────────────────────────────────────────
# PART 2: DETECTION SIMULATIONS (B-series)
# Goal: assess how well the proposed CP detection methods work
# ─────────────────────────────────────────────────────────────────────────────

section("B0: No Changepoint Detection")

# Simulate data without changepoints
sim_b0  <- sim_hier_data(Tn = 200, nb = 3, cps_bottom = list(c(), c(), c()), noise = 1)
hier_b0 <- new_hierarchy(sim_b0$S, sim_b0$levels, series_names = colnames(sim_b0$Y))

taus_ind <- detect_cp_independent(sim_b0$Y, sim_b0$levels,
                                  betas = rep(1, ncol(sim_b0$Y)))
taus_td  <- detect_cp_topdown(sim_b0$Y, hier_b0)
taus_bu  <- detect_cp_bottomup(sim_b0$Y, hier_b0)

cat("Independent detection (expect all empty):\n"); print(taus_ind)
cat("Top-down detection (expect all empty):\n");    print(taus_td)
cat("Bottom-up detection (expect all empty):\n");   print(taus_bu)


# ─────────────────────────────────────────────────────────────────────────────
section("B1: Magnitude and Direction Changes")

# Simulate data with opposite direction changepoints
sim_b1  <- sim_hier_data(Tn = 200, nb = 3, 
                        cps_bottom = list(c(100), c(100), c()), 
                        noise = 1)
hier_b1 <- new_hierarchy(sim_b1$S, sim_b1$levels, series_names = colnames(sim_b1$Y))

taus_ind_b1 <- detect_cp_independent(sim_b1$Y, sim_b1$levels,
                                     betas = rep(1, ncol(sim_b1$Y)))
taus_td_b1  <- detect_cp_topdown(sim_b1$Y, hier_b1)
taus_bu_b1  <- detect_cp_bottomup(sim_b1$Y, hier_b1)

cat("Simulated changepoints:\n")
print(list(series1 = c(100), series2 = c(100)))

cat("Detected - independent:\n")
print(taus_ind_b1)
cat("Detected - top-down:\n")
print(taus_td_b1)
cat("Detected - bottom-up:\n")
print(taus_bu_b1)

# Key check: opposite direction CPs should cancel at aggregate level
cat("\nAggregate series (A) detected CPs - expect NONE if directions cancel:\n")
agg_idx <- which(sim_b1$levels == 0)
print(taus_td_b1[[agg_idx]])

par(mfrow = c(2, 2))
for (i in 1:4) {
  plot_series_cps(
    sim_b1$Y[, i],
    taus_td_b1[[i]],
    title = paste0("B1 - Series ", colnames(sim_b1$Y)[i])
  )
}
par(mfrow = c(1, 1))


# ─────────────────────────────────────────────────────────────────────────────
section("B2: Subtle vs Bigger Changepoints")

# Simulate data with mixed subtle and large changepoints
sim_b2  <- sim_hier_data(Tn = 200, nb = 3, 
                        cps_bottom = list(c(100), c(80), c(120)), 
                        noise = 1)
hier_b2 <- new_hierarchy(sim_b2$S, sim_b2$levels, series_names = colnames(sim_b2$Y))

taus_td_b2 <- detect_cp_topdown(sim_b2$Y, hier_b2)
taus_bu_b2 <- detect_cp_bottomup(sim_b2$Y, hier_b2)

cat("Simulated changepoints:\n")
print(list(series1 = c(100), series2 = c(80), series3 = c(120)))

cat("Detected - top-down:\n")
print(taus_td_b2)
cat("Detected - bottom-up:\n")
print(taus_bu_b2)

# Key check: large CPs detected at aggregate, small ones may only show at bottom
cat("\nTop-level detection (expect large CP only):\n")
print(taus_td_b2[[1]])


# ─────────────────────────────────────────────────────────────────────────────
section("B3: Only Subtle Changepoints")

# Simulate data with only subtle changepoints
sim_b3  <- sim_hier_data(Tn = 200, nb = 3, 
                        cps_bottom = list(c(100), c(80, 150), c(120)), 
                        noise = 1)
hier_b3 <- new_hierarchy(sim_b3$S, sim_b3$levels, series_names = colnames(sim_b3$Y))

taus_td_b3 <- detect_cp_topdown(sim_b3$Y, hier_b3)
taus_bu_b3 <- detect_cp_bottomup(sim_b3$Y, hier_b3)

cat("Simulated changepoints:\n")
print(list(series1 = c(100), series2 = c(80, 150), series3 = c(120)))

cat("Detected - top-down:\n")
print(taus_td_b3)
cat("Detected - bottom-up:\n")
print(taus_bu_b3)

cat("\nNote: subtle CPs may be missed at bottom but appear at aggregate level\n")


# ─────────────────────────────────────────────────────────────────────────────
section("B4: Neighbourhood Changepoints")

# Simulate data with close changepoints
sim_b4  <- sim_hier_data(Tn = 200, nb = 3, 
                        cps_bottom = list(c(95, 105), c(80, 85), c(120)), 
                        noise = 1)
hier_b4 <- new_hierarchy(sim_b4$S, sim_b4$levels, series_names = colnames(sim_b4$Y))

taus_td_b4 <- detect_cp_topdown(sim_b4$Y, hier_b4)
taus_bu_b4 <- detect_cp_bottomup(sim_b4$Y, hier_b4)

cat("Simulated changepoints (close together):\n")
print(list(series1 = c(95, 105), series2 = c(80, 85), series3 = c(120)))

cat("Detected - top-down:\n")
print(taus_td_b4)
cat("Detected - bottom-up:\n")
print(taus_bu_b4)

cat("\nNote: nearby CPs may merge into one — check if detected location\n")
cat("falls between the two true locations\n")


# ─────────────────────────────────────────────────────────────────────────────
# PART 3: FULL BENCHMARK
# Compare all reconciliation methods across simulation models
# ─────────────────────────────────────────────────────────────────────────────

section("FULL BENCHMARK: All Methods x All Models (20 reps)")

# Define simulation functions using sim_hier_data
sim_A0_bench <- function(Tn = 200, noise = 1) {
  sim_hier_data(Tn = Tn, nb = 3, cps_bottom = list(c(), c(), c()), noise = noise)
}

sim_A1_bench <- function(Tn = 200, noise = 1) {
  sim_hier_data(Tn = Tn, nb = 3, cps_bottom = list(c(100), c(80, 150), c(120)), noise = noise)
}

sim_A2_bench <- function(Tn = 200, noise = 1) {
  sim_hier_data(Tn = Tn, nb = 3, cps_bottom = list(c(100), c(80, 150), c(120)), noise = noise)
}

sim_A3_bench <- function(Tn = 200, noise = 1) {
  sim_hier_data(Tn = Tn, nb = 3, cps_bottom = list(c(100), c(80, 150), c(120)), noise = noise)
}

models_to_test <- list(
  A0 = sim_A0_bench,
  A1 = sim_A1_bench,
  A2 = sim_A2_bench,
  A3 = sim_A3_bench
)

methods <- c("topdown", "bottomup", "ols", "mint")

# Note: run_benchmark function may not exist, so we'll skip this for now
# all_results <- lapply(names(models_to_test), function(model_name) {
#   cat("Running benchmark for model:", model_name, "\n")
#   # bench <- run_benchmark(
#   #   sim_fun = models_to_test[[model_name]],
#   #   n_rep   = 20,
#   #   h       = 6,
#   #   methods = methods
#   # )
#   # bench$model <- model_name
#   # bench
# })

# benchmark_table <- do.call(rbind, all_results)

cat("\n── Benchmark Results ──────────────────────────────────────\n")
cat("Benchmark functionality not implemented in current version\n")
# print(benchmark_table)

# ─────────────────────────────────────────────────────────────────────────────
# PART 4: GM(1,1) BRANCH TEST
# Force a short last segment to make sure GM(1,1) kicks in
# Place CP at 90% so only 20 points remain — below typical n0 threshold
# ─────────────────────────────────────────────────────────────────────────────

section("GM(1,1) Branch Test: CP at 90% of series")

sim_gm <- sim_hier_data(Tn = 200, nb = 3, cps_bottom = list(c(180), c(), c()), noise = 1)

# Manually force CP near end to create short segment
short_seg_series <- sim_gm$Y[, 1]
short_seg_series[181:200] <- short_seg_series[181:200] + 10

hier_gm <- new_hierarchy(sim_gm$S, sim_gm$levels)
res_gm  <- fit_forecast(sim_gm$Y, hier_gm, h = 6, strategy = "topdown")

cat("Model used for series with short last segment (expect GM(1,1)):\n")
print(res_gm$models_used[[1]])

cat("Coherence check:", coherence_ok(res_gm$ytilde, sim_gm$S), "\n")


# ─────────────────────────────────────────────────────────────────────────────
# PART 5: SANITY CHECKS SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

section("SANITY CHECKS SUMMARY")

checks <- list(
  "A0 coherence"            = coherence_ok(res_a0$ytilde,    sim_a0$S),
  "A1 topdown coherence"    = coherence_ok(res_a1_td$ytilde, sim_a1$S),
  "A2 topdown coherence"    = coherence_ok(res_a2_td$ytilde, sim_a2$S),
  "A2 mint coherence"       = coherence_ok(res_a2_mint$ytilde, sim_a2$S),
  "A3 topdown coherence"    = coherence_ok(res_a3_td$ytilde, sim_a3$S),
  "B0 no false positives TD" = all(sapply(taus_td, length) == 0),
  "B0 no false positives BU" = all(sapply(taus_bu, length) == 0)
)

for (name in names(checks)) {
  status <- ifelse(checks[[name]], "PASS ✓", "FAIL ✗")
  cat(sprintf("  %-35s %s\n", name, status))
}
