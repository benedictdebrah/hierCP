# Rolling-origin evaluation on datasets::Seatbelts for the case-study vignette.
# Run from the repository root with hierCP installed (a few minutes on 4 cores):
#   Rscript data-raw/seatbelts_evaluation.R
# Road casualties in Great Britain, monthly, 1969-1984. The law requiring front
# seat belts took effect on 31 January 1983 (observation 170 is February 1983).
# All choices were fixed before looking at forecast errors; all are reported.
# Writes data-raw/seatbelts_evaluation.csv.
library(hierCP)
B <- matrix(Seatbelts[, c("drivers", "front", "rear")], ncol = 3)
S <- rbind(diag(3), c(1, 1, 0), 1)
hier <- new_hierarchy(S, c(2, 2, 2, 1, 0),
                      c("Drivers", "Front passengers", "Rear passengers", "Front seats", "Total"))
Y <- B %*% t(S)
colnames(Y) <- hier$names
h <- 6
origins <- seq(120, 186, by = 6)
penalty <- function(x) cp_penalty(x, "trend", autocorrelation = TRUE)

hiercp <- function(strategy, reconciliation) {
  force(strategy) # otherwise every method would use the last values of the loop
  force(reconciliation)
  function(past) fit_forecast(past, hier, h = h, strategy = strategy,
                              reconciliation = reconciliation,
                              cost = "trend", betas = penalty, period = 12)$ytilde
}
methods <- list(
  seasonal_naive = function(past) past[nrow(past) - 12 + seq_len(h), ],
  seasonal_arima_sum = function(past) {
    f <- sapply(1:3, function(j) {
      forecast::forecast(forecast::auto.arima(ts(past[, j], frequency = 12)), h = h)$mean
    })
    reconcile(f, S)
  }
)
for (s in c("none", "independent", "topdown", "coupled")) {
  for (r in c("sum", "mint")) methods[[paste(s, r, sep = "_")]] <- hiercp(s, r)
}
jobs <- expand.grid(origin = origins, method = names(methods), stringsAsFactors = FALSE)
res <- parallel::mclapply(seq_len(nrow(jobs)), function(k) {
  past <- Y[seq_len(jobs$origin[k]), ]
  e <- Y[jobs$origin[k] + seq_len(h), ] - methods[[jobs$method[k]]](past)
  colMeans(abs(e)) / colMeans(abs(diff(past, lag = 12))) # MASE at this origin
}, mc.cores = max(1, min(4, parallel::detectCores())), mc.preschedule = FALSE)
bad <- vapply(res, inherits, NA, "try-error")
if (any(bad)) stop(res[[which(bad)[1]]])
res <- cbind(jobs, do.call(rbind, res))
write.csv(res, "data-raw/seatbelts_evaluation.csv", row.names = FALSE)

period <- cut(res$origin, c(0, 163, 169, Inf), labels = c("before", "law_in_forecast", "after"))
avg <- rowMeans(res[hier$names])
print(table(period[res$method == "seasonal_naive"]))
print(round(cbind(tapply(avg, list(res$method, period), mean), all = tapply(avg, res$method, mean)), 2)[names(methods), ])
cat("\nBy series, all origins\n")
print(round(t(sapply(names(methods), function(m) colMeans(res[res$method == m, hier$names]))), 2))
cat("\nAverage MASE by origin\n")
w <- sapply(names(methods), function(m) avg[res$method == m])
rownames(w) <- origins
print(round(w, 2))
