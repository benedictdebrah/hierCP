# Reference values for tests/testthat/test_reconcile.R, computed by package hts.
suppressMessages(library(hts))
S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)
o <- c(7, 5, 6, 1:4) # hts puts the total first
# Deterministic, irregular numbers, so that no random generator is involved.
E <- outer(1:25, 1:4, function(t, i) sin(t^1.5 * i)) %*% t(S) +
  outer(1:25, 1:7, function(t, i) cos(t^1.3 * i) / 2)
f <- outer(1:2, 1:7, function(t, i) sin(t + i^2))
mint <- MinT(ts(f[, o]), nodes = list(2, c(2, 2)), residual = E[, o],
             covariance = "shr", keep = "all", algorithms = "lu")
wls <- combinef(ts(f[, o]), nodes = list(2, c(2, 2)), keep = "all",
                weights = 1 / colMeans(E^2)[o], algorithms = "lu")
for (x in list(mint, wls)) dput(as.numeric(as.matrix(x)[, order(o)]), control = "digits17")
cat("hts", format(packageVersion("hts")), "\n")
