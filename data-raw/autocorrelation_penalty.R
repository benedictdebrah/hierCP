# Error rates of the independent-noise and autocorrelation-aware penalties.
# Run from the repository root with hierCP installed (about 3 minutes on 4 cores):
#   Rscript data-raw/autocorrelation_penalty.R
# AR(1) noise with unit variance. `jump` (in noise standard deviations) at 60% of
# the series. Writes data-raw/autocorrelation_penalty.csv.
library(hierCP)
reps <- 500 # standard error at most 0.023

grid <- expand.grid(phi = c(0, 0.3, 0.6, 0.8), n = c(50, 200, 500), jump = c(0, 1.5, 3),
                    cost = c("mean", "gaussian"), stringsAsFactors = FALSE)
one <- function(g) {
  f <- if (g$cost == "mean") segment_cost_mean else segment_cost_gaussian
  cp <- round(0.6 * g$n)
  x <- as.numeric(if (g$phi == 0) rnorm(g$n) else
    arima.sim(list(ar = g$phi), g$n) * sqrt(1 - g$phi^2)) + g$jump * (seq_len(g$n) > cp)
  unlist(lapply(c(independent = FALSE, aware = TRUE), function(a) {
    tau <- detect_cp_window(x, cost_fun = f, beta = cp_penalty(x, g$cost, autocorrelation = a))
    near <- any(abs(tau - cp) <= 10)
    c(any_false = if (g$jump == 0) length(tau) > 0 else length(tau) > near, found = near)
  }))
}
out <- parallel::mclapply(seq_len(nrow(grid)), function(i) {
  set.seed(i)
  rowMeans(replicate(reps, one(grid[i, ])))
}, mc.cores = max(1, min(4, parallel::detectCores() - 1)), mc.preschedule = FALSE)
out <- cbind(grid, do.call(rbind, out))
out[out$jump == 0, c("independent.found", "aware.found")] <- NA
write.csv(out, "data-raw/autocorrelation_penalty.csv", row.names = FALSE)
print(out)
