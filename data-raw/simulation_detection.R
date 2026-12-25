# Do hierarchical detectors find changes better than independent detection?
# Run from the repository root with hierCP installed:
#   Rscript data-raw/simulation_detection.R
# Takes about 10 minutes on 4 cores.
# Every detector is first tuned so that 10% of hierarchies without changes give
# any false changepoint, so that differences in power are not differences in
# false-positive rate. Writes data-raw/simulation_detection.csv.
library(hierCP)
null_reps <- 500
arg <- commandArgs(TRUE)
reps <- if (length(arg)) as.integer(arg[1]) else 300
target <- 0.10
cores <- max(1, min(4, parallel::detectCores()))
n <- 200
S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)
levels <- c(2, 2, 2, 2, 1, 1, 0)
hier <- new_hierarchy(S, levels)

# Baseline: all bottom series change together or not at all.
detect_common <- function(Y, m) {
  B <- Y[, 1:4]
  B <- B / rep(sqrt(apply(B, 2, noise_variance)), each = n)
  cum <- rbind(0, apply(B, 2, cumsum))
  total <- c(0, cumsum(rowSums(B^2)))
  cost <- function(s, t) {
    d <- cum[rep(t + 1, length(s)), , drop = FALSE] - cum[s + 1, , drop = FALSE]
    total[t + 1] - total[s + 1] - rowSums(d^2) / (t - s)
  }
  rep(list(hierCP:::pelt(n, cost, m * log(n), numeric(n + 1), 1L, TRUE)), 7)
}
beta <- function(m) function(x) cp_penalty(x, multiplier = m)
detectors <- list(
  independent = function(Y, m) detect_cp_independent(Y, betas = beta(m)),
  topdown = function(Y, m) detect_cp_topdown(Y, hier, betas = beta(m)),
  bottomup = function(Y, m) detect_cp_bottomup(Y, hier, betas = beta(m)),
  topdown_strict = function(Y, m) detect_cp_topdown(Y, hier, betas = beta(m), inheritance = "strict"),
  coupled = function(Y, m) detect_cp_coupled(Y, hier, betas = beta(m)),
  coupled_strong = function(Y, m) detect_cp_coupled(Y, hier, eta = 2.5, betas = beta(m)),
  common = detect_common
)
simulate <- function(cps, jumps, seed) {
  sim_hier_data(n, S = S, levels = levels, cps_bottom = cps, jumps = jumps, seed = seed)
}

# 1. For each null data set, find by bisection the multiplier above which nothing
# is detected; its 90% quantile gives the target rate.
critical <- function(f, Y) {
  range <- c(0.4, 5)
  for (i in 1:7) {
    mid <- mean(range)
    range[if (any(lengths(f(Y, mid)) > 0)) 1 else 2] <- mid
  }
  mean(range)
}
tuning_file <- "data-raw/simulation_detection_tuning.csv"
if (!file.exists(tuning_file)) { # delete the file to tune again
crit <- do.call(rbind, parallel::mclapply(seq_len(null_reps), function(i) {
  Y <- simulate(rep(list(NULL), 4), NULL, i)$Y
  vapply(detectors, critical, numeric(1), Y = Y)
}, mc.cores = cores))
write.csv(data.frame(detector = names(detectors),
                     multiplier = round(apply(crit, 2, quantile, 1 - target), 2),
                     false_positive_rate_at_2.5 = colMeans(crit > 2.5)),
          tuning_file, row.names = FALSE)
}
tuning <- read.csv(tuning_file)
print(tuning)
m <- setNames(tuning$multiplier, tuning$detector)

# 2. Power. Jumps are in noise standard deviations.
at <- function(...) list(...)
scenarios <- list(
  shared_weak = list(at(120, 120, 120, 120), at(0.6, 0.6, 0.6, 0.6)),
  shared = list(at(120, 120, 120, 120), at(1, 1, 1, 1)),
  subtree = list(at(120, 120, NULL, NULL), at(1, 1, NULL, NULL)),
  single = list(at(120, NULL, NULL, NULL), at(1, NULL, NULL, NULL)),
  cancelling = list(at(120, 120, NULL, NULL), at(1, -1, NULL, NULL)),
  staggered = list(at(90, 105, 120, 135), at(1, 1, 1, 1)),
  shared_strong = list(at(120, 120, 120, 120), at(3, 3, 3, 3))
)
score <- function(taus, cps, series) {
  a <- as.data.frame(do.call(rbind, Map(cp_accuracy, taus[series], cps[series], n = n, tol = 10)))
  true <- lengths(cps[series])
  c(recall = sum(a$recall * true) / sum(true),
    false = sum(a$n_detected * (1 - a$precision)))
}
jobs <- expand.grid(rep = seq_len(reps), scenario = names(scenarios), stringsAsFactors = FALSE)
res <- parallel::mclapply(seq_len(nrow(jobs)), function(k) {
  sc <- scenarios[[jobs$scenario[k]]]
  sim <- simulate(sc[[1]], sc[[2]], 1e5 + k)
  sapply(names(detectors), function(d) score(detectors[[d]](sim$Y, m[[d]]), sim$cps, 1:4))
}, mc.cores = cores)
bad <- vapply(res, inherits, NA, "try-error")
if (any(bad)) stop(sum(bad), " replicates failed: ", res[[which(bad)[1]]])
res <- simplify2array(res) # score x detector x job
out <- do.call(rbind, lapply(names(scenarios), function(sc) {
  r <- res[, , jobs$scenario == sc]
  diff <- r - r[, rep("independent", dim(r)[2]), ]
  se <- function(a) apply(a, 1:2, sd) / sqrt(reps)
  data.frame(scenario = sc, detector = names(detectors), multiplier = round(m, 3),
             recall = rowMeans(r["recall", , ]), recall_gain = rowMeans(diff["recall", , ]),
             recall_gain_se = se(diff)["recall", ], false = rowMeans(r["false", , ]),
             false_gain = rowMeans(diff["false", , ]), false_gain_se = se(diff)["false", ],
             row.names = NULL)
}))
write.csv(out, "data-raw/simulation_detection.csv", row.names = FALSE)
options(width = 150)
print(cbind(out[1:2], round(out[-(1:2)], 3)))
