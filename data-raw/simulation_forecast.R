# Does using changepoints, and sharing them across a hierarchy, improve forecasts?
# Run from the repository root with hierCP installed:
#   Rscript data-raw/simulation_forecast.R [replicates] [replicates for ARIMA and XGBoost]
# Takes about 20 minutes on 4 cores, mostly for ARIMA and XGBoost.
# Factorial: detector x base model x reconciliation, with the true changepoints
# ("oracle") and no changepoints ("none") as controls. The score is the squared
# error for 6 steps ahead divided by the noise variance of each series, averaged.
# Writes data-raw/simulation_forecast.csv.
library(hierCP)
arg <- commandArgs(TRUE)
reps <- if (length(arg)) as.integer(arg[1]) else 200
slow_reps <- if (length(arg) > 1) as.integer(arg[2]) else min(50, reps)
cores <- max(1, min(4, parallel::detectCores()))
n <- 200
h <- 6
S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)
levels <- c(2, 2, 2, 2, 1, 1, 0)
hier <- new_hierarchy(S, levels)
sds <- c(1, 1, 2, 3)

late <- 170 # leaves 30 observations after the change
scenarios <- list(
  none = list(cps = rep(list(NULL), 4), jumps = NULL),
  shared = list(cps = rep(list(120), 4), jumps = as.list(2 * sds)),
  late = list(cps = rep(list(late), 4), jumps = as.list(2 * sds)),
  weak = list(cps = rep(list(120), 4), jumps = as.list(0.7 * sds)),
  cancelling = list(cps = list(late, late, NULL, NULL), jumps = list(3, -3, NULL, NULL))
)
tuning <- read.csv("data-raw/simulation_detection_tuning.csv")
tuned <- setNames(tuning$multiplier, tuning$detector)
jobs <- expand.grid(rep = seq_len(reps), scenario = names(scenarios), phi = c(0, 0.5),
                    stringsAsFactors = FALSE)

run <- function(k) {
  g <- jobs[k, ]
  sc <- scenarios[[g$scenario]]
  sim <- sim_hier_data(n + h, S = S, levels = levels, cps_bottom = sc$cps, jumps = sc$jumps,
                       noise = sds, rho = 0.3, phi = g$phi, seed = k)
  Y <- sim$Y[1:n, ] + rep(30 * rowSums(S), each = n) # positive, as GM(1,1) needs
  actual <- sim$Y[n + 1:h, ] + rep(30 * rowSums(S), each = h)
  Sigma <- outer(sds, sds) * (0.3 + 0.7 * diag(4))
  v <- diag(S %*% Sigma %*% t(S))
  # Multipliers from simulation_detection.R give all detectors the same
  # false-positive rate for independent noise.
  b <- function(d) {
    force(d)
    function(x) cp_penalty(x, multiplier = tuned[[d]], autocorrelation = g$phi > 0)
  }
  none <- rep(list(integer(0)), 7)
  taus <- list(
    none = none, oracle = unname(sim$cps),
    independent = detect_cp_independent(Y, betas = b("independent")),
    topdown = detect_cp_topdown(Y, hier, betas = b("topdown")),
    bottomup = detect_cp_bottomup(Y, hier, betas = b("bottomup")),
    coupled = detect_cp_coupled(Y, hier, betas = b("coupled"))[1:7]
  )
  cache <- new.env()
  base <- function(j, tau, model) { # detectors often agree, so reuse fits
    key <- paste(j, max(0, tau), model)
    if (is.null(cache[[key]])) {
      x <- last_segment(Y[, j], tau)
      cache[[key]] <- if (model == "proposal") {
        # The proposal's rule: XGBoost without changes, GM(1,1) for short segments
        base_forecast_last_segment(x, h, n_star = 35, model = if (length(tau)) "arima" else "xgboost")
      } else base_forecast_last_segment(x, h, model = model)
    }
    cache[[key]]
  }
  fit <- function(tau, model) {
    f <- lapply(1:7, function(j) base(j, tau[[j]], model))
    E <- sapply(1:7, function(j) {
      r <- attr(f[[j]], "residuals")
      c(rep(NA, n - length(r)), r)
    })
    # A last segment of one or two points has too few residuals for a variance.
    few <- colSums(!is.na(E)) < 3
    if (any(few)) E[, few] <- within(tau)[, few]
    list(yhat = sapply(f, as.numeric), E = E)
  }
  # Mean-model residuals of whole series, each segment centred separately.
  within <- function(tau) sapply(1:7, function(j) {
    Y[, j] - ave(Y[, j], findInterval(seq_len(n) - 1, tau[[j]]))
  })
  mse <- function(f) mean(colMeans((actual - f)^2) / v)
  rec <- function(yhat, m, E = NULL) reconcile_forecasts(yhat, S, m, E)
  out <- list()
  add <- function(d, model, method, value) {
    out[[length(out) + 1]] <<- data.frame(detector = d, model = model, method = method, mse = value)
  }
  for (d in names(taus)) {
    for (model in c("mean", if (g$rep <= slow_reps) c("arima", "proposal"))) {
      a <- fit(taus[[d]], model)
      add(d, model, "sum", mse(rec(a$yhat, "bu")))
      add(d, model, "ols", mse(rec(a$yhat, "ols")))
      add(d, model, "wls_struct", mse(rec(a$yhat, "wls_struct")))
      if (model == "proposal") next
      add(d, model, "mint", mse(suppressWarnings(rec(a$yhat, "mint_shrink", a$E))))
      # Same base forecasts, but the covariance from fits that ignore changes.
      add(d, model, "mint_full", mse(rec(a$yhat, "mint_shrink", fit(none, model)$E)))
      if (model == "mean") add(d, model, "mint_within", mse(rec(a$yhat, "mint_shrink", within(taus[[d]]))))
    }
    det <- switch(d, none = , oracle = NULL, independent = function(Y) detect_cp_independent(Y, betas = b("independent")),
      topdown = function(Y) detect_cp_topdown(Y, hier, betas = b("topdown")),
      bottomup = function(Y) detect_cp_bottomup(Y, hier, betas = b("bottomup")), NULL)
    if (d %in% c("none", "oracle", "independent")) {
      # For the controls, validation periods use the same known changepoints.
      if (is.null(det)) det <- function(Z) lapply(taus[[d]], function(t) t[t < nrow(Z)])
      f0 <- structured_fit(Y, hier, h, lambda = 0, taus = taus[[d]])
      add(d, "ar1", "sum", mse(f0$ytilde))
      f1 <- structured_fit(Y, hier, h, taus = taus[[d]], detect = det)
      add(d, "ar1", "structured", mse(f1$ytilde))
    }
  }
  cbind(g, do.call(rbind, out), row.names = NULL)
}
res <- parallel::mclapply(seq_len(nrow(jobs)), run, mc.cores = cores, mc.preschedule = FALSE)
bad <- vapply(res, inherits, NA, "try-error")
if (any(bad)) stop(sum(bad), " replicates failed: ", res[[which(bad)[1]]])
res <- do.call(rbind, res)
if (nzchar(Sys.getenv("KEEP_RAW"))) saveRDS(res, Sys.getenv("KEEP_RAW"))

summary <- aggregate(mse ~ phi + scenario + detector + model + method, res,
                     function(x) c(mean = mean(x), se = sd(x) / sqrt(length(x))))
summary <- do.call(data.frame, summary)
names(summary)[6:7] <- c("mse", "se")
write.csv(summary, "data-raw/simulation_forecast.csv", row.names = FALSE)

# Paired comparisons: ratio of mean errors, and the difference in its standard errors.
compare <- function(a, b, by) {
  m <- merge(res[a(res), ], res[b(res), ], by = c("rep", "scenario", "phi", by))
  key <- do.call(paste, c(m[c("phi", "scenario", by)], sep = " | "))
  t(sapply(split(m, key), function(x) {
    d <- x$mse.x - x$mse.y
    c(ratio = mean(x$mse.x) / mean(x$mse.y), z = if (all(d == 0)) 0 else mean(d) / (sd(d) / sqrt(nrow(x))))
  }))
}
options(width = 160)
cat("\n## Detector against independent detection (mean model)\n")
for (d in c("none", "oracle", "topdown", "bottomup", "coupled")) {
  cat("\n", d, "\n")
  print(round(compare(function(r) r$detector == d & r$model == "mean" & r$method == "sum",
                      function(r) r$detector == "independent" & r$model == "mean" & r$method == "sum",
                      character()), 3))
}
cat("\n## Base models with independent detection, against ARIMA (sum)\n")
for (mo in c("mean", "proposal", "ar1")) {
  cat("\n", mo, "\n")
  print(round(compare(function(r) r$detector == "independent" & r$model == mo & r$method == "sum",
                      function(r) r$detector == "independent" & r$model == "arima" & r$method == "sum",
                      character()), 3))
}
cat("\n## Reconciliation against bottom-up, independent and oracle changepoints\n")
for (d in c("independent", "oracle")) for (mo in c("mean", "arima")) {
  for (me in c("ols", "wls_struct", "mint", "mint_full", if (mo == "mean") "mint_within")) {
    cat("\n", d, mo, me, "\n")
    print(round(compare(function(r) r$detector == d & r$model == mo & r$method == me,
                        function(r) r$detector == d & r$model == mo & r$method == "sum", character()), 3))
  }
}
cat("\n## Covariance for MinT (mean model): after the last change against whole series,\n",
    "  and all segments, each centred, against after the last change\n")
for (d in c("independent", "topdown", "coupled")) {
  for (p in list(c("mint", "mint_full"), c("mint_within", "mint"))) {
    cat("\n", d, p[1], "against", p[2], "\n")
    print(round(compare(function(r) r$detector == d & r$model == "mean" & r$method == p[1],
                        function(r) r$detector == d & r$model == "mean" & r$method == p[2], character()), 3))
  }
}
cat("\n## Structured regularization against lambda = 0 (AR(1) models)\n")
for (d in c("none", "independent", "oracle")) {
  cat("\n", d, "\n")
  print(round(compare(function(r) r$detector == d & r$method == "structured",
                      function(r) r$detector == d & r$model == "ar1" & r$method == "sum", character()), 3))
}
