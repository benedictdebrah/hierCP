# False-positive rates of the default penalties on series without changes.
# Run from the repository root with hierCP installed (about 2 minutes):
#   Rscript data-raw/penalty_calibration.R
# Writes data-raw/penalty_calibration.csv.
library(hierCP)
reps <- 1000 # standard error at most 0.016

rate <- function(n, cost, multiplier, phi = 0) {
  f <- switch(cost, mean = segment_cost_mean, gaussian = segment_cost_gaussian,
              trend = segment_cost_trend)
  mean(replicate(reps, {
    x <- if (phi == 0) rnorm(n) else as.numeric(arima.sim(list(ar = phi), n))
    length(detect_cp_window(x, cost_fun = f, beta = cp_penalty(x, cost, multiplier))) > 0
  }))
}

grid <- rbind(
  expand.grid(n = c(50, 100, 200, 500), cost = "mean", multiplier = c(2, 2.5, 3), phi = 0),
  expand.grid(n = c(50, 100, 200, 500), cost = "gaussian", multiplier = c(2, 3, 4), phi = 0),
  expand.grid(n = c(50, 200), cost = c("mean", "gaussian"), multiplier = NA, phi = c(0.3, 0.6)),
  expand.grid(n = c(50, 100, 200, 500), cost = "trend", multiplier = c(2.5, 3, 3.5), phi = 0)
)
grid$multiplier <- ifelse(is.na(grid$multiplier), ifelse(grid$cost == "mean", 2.5, 3), grid$multiplier)
grid$rate <- unlist(parallel::mclapply(seq_len(nrow(grid)), function(i) {
  set.seed(i)
  with(grid[i, ], rate(n, as.character(cost), multiplier, phi))
}, mc.cores = max(1, min(4, parallel::detectCores() - 1))))
write.csv(grid, "data-raw/penalty_calibration.csv", row.names = FALSE)
print(grid)
