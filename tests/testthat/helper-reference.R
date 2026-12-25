# Independent reference: try every segmentation of a short series.
brute_force <- function(x, beta, cost = segment_cost_mean, pen = function(t) 0,
                        min_seg_len = 1, max_cp = Inf) {
  n <- length(x)
  best <- list(value = Inf, tau = NULL)
  for (m in 0:(2^(n - 1) - 1)) {
    tau <- which(bitwAnd(m, 2^(0:(n - 2))) > 0)
    ends <- c(0, tau, n)
    if (length(tau) > max_cp || any(diff(ends) < min_seg_len)) next
    value <- objective(x, tau, beta, cost, pen)
    if (value < best$value) best <- list(value = value, tau = tau)
  }
  best
}

objective <- function(x, tau, beta, cost = segment_cost_mean, pen = function(t) 0) {
  ends <- c(0, tau, length(x))
  segs <- vapply(seq_len(length(ends) - 1), function(i) {
    cost(x, ends[i] + 1, ends[i + 1])
  }, numeric(1))
  sum(segs) + beta * length(tau) + sum(vapply(tau, pen, numeric(1)))
}

toy_hierarchy <- function() {
  new_hierarchy(rbind(diag(2), 1), c(1, 1, 0), c("A", "B", "Total"))
}
toy_data <- function(n = 60) {
  B <- cbind(c(rnorm(n / 2), rnorm(n / 2, 8)), rnorm(n, 5))
  cbind(B, rowSums(B))
}
