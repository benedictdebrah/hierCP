# Does seasonal adjustment by deseasonalise() cause or hide changepoints?
# Run from the repository root with hierCP installed (about 2 minutes):
#   Rscript data-raw/seasonal_adjustment.R
# Monthly data, independent unit-variance noise, seasonal amplitude 3, and a jump
# at 60% of the series. "none" has no seasonality and no adjustment.
# Writes data-raw/seasonal_adjustment.csv.
library(hierCP)
reps <- 1000 # standard error at most 0.016
grid <- expand.grid(n = c(48, 120, 240), jump = c(0, 1.5, 5, 20),
                    data = c("none", "seasonal", "adjusted"), stringsAsFactors = FALSE)
out <- parallel::mclapply(seq_len(nrow(grid)), function(i) {
  g <- grid[i, ]
  cp <- round(0.6 * g$n)
  set.seed(1000 + (i - 1) %% 12) # same noise for the three versions
  rowMeans(replicate(reps, {
    x <- rnorm(g$n) + g$jump * (seq_len(g$n) > cp)
    if (g$data != "none") x <- x + 3 * sin(2 * pi * seq_len(g$n) / 12)
    if (g$data == "adjusted") x <- deseasonalise(x, 12)$adjusted
    tau <- detect_cp_window(x)
    near <- any(abs(tau - cp) <= 5) && g$jump > 0
    c(any_false = length(tau) > near, found = near)
  }))
}, mc.cores = max(1, min(4, parallel::detectCores())), mc.preschedule = FALSE)
out <- cbind(grid, do.call(rbind, out))
out$found[out$jump == 0] <- NA
write.csv(out, "data-raw/seasonal_adjustment.csv", row.names = FALSE)
print(out)
