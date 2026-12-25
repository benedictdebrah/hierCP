# The documented objective, written independently of the package code.
J <- function(taus, Y, parents, children, eta, eta_parent, cap, betas, v) {
  d <- function(t, A) if (length(A)) min(cap, min(abs(t - A))) else cap
  sum(vapply(seq_along(taus), function(j) {
    objective(Y[, j], taus[[j]], betas[j]) / v[j] +
      eta * sum(vapply(taus[[j]], function(t) {
        sum(vapply(parents[[j]], function(q) d(t, taus[[q]]), 1))
      }, 1)) +
      eta_parent * (length(children[[j]]) > 0) *
      sum(vapply(taus[[j]], d, 1, A = unlist(taus[children[[j]]])))
  }, 1))
}
subsets <- function(n) lapply(0:(2^(n - 1) - 1), function(m) which(bitwAnd(m, 2^(0:(n - 2))) > 0))

# Bottoms 1-3; series 4 = 1 + 2; series 5 = total, with children 3 and 4.
S5 <- rbind(diag(3), c(1, 1, 0), 1)
hier5 <- new_hierarchy(S5, c(2, 2, 2, 1, 0))
parents5 <- list(4, 4, 5, 5, NULL)
children5 <- list(NULL, NULL, NULL, 1:2, 3:4)
random_data <- function(n, k = 3) {
  vapply(seq_len(k), function(i) rnorm(n) + 3 * rbinom(1, 1, 0.7) * (seq_len(n) > sample(n - 1, 1)), numeric(n))
}

test_that("no single series can be improved: exhaustive search", {
  all <- subsets(9)
  for (i in 1:25) {
    set.seed(i)
    Y <- random_data(9) %*% t(S5)
    eta <- runif(2, 0, 2)
    cap <- sample(1:4, 1)
    v <- apply(Y, 2, noise_variance)
    betas <- v * runif(5, 0.5, 4)
    fit <- detect_cp_coupled(Y, hier5, eta[1], eta[2], align_cap = cap, betas = betas)
    f <- function(taus) J(taus, Y, parents5, children5, eta[1], eta[2], cap, betas, v)
    best <- f(fit)
    expect_equal(attr(fit, "objective"), best)
    for (j in 1:5) {
      others <- vapply(all, function(a) f(replace(fit, j, list(a))), 1)
      expect_gte(min(others), best - 1e-8)
    }
  }
})

test_that("two series reach the joint minimum in most small problems", {
  # Exhaustive over both series; a blockwise method may miss some.
  hier <- new_hierarchy(matrix(c(1, 1), 2, 1), c(1, 0))
  all <- subsets(7)
  hit <- vapply(1:15, function(i) {
    set.seed(i)
    Y <- random_data(7, 2)
    v <- apply(Y, 2, noise_variance)
    f <- function(a, b) J(list(a, b), Y, list(2, NULL), list(NULL, 1), 1, 1, 3, 2 * v, v)
    fit <- detect_cp_coupled(Y, hier, align_cap = 3, betas = 2 * v)
    best <- min(vapply(all, function(a) min(vapply(all, f, 1, a = a)), 1))
    expect_gte(attr(fit, "objective"), best - 1e-8)
    attr(fit, "objective") < best + 1e-8
  }, logical(1))
  expect_gte(mean(hit), 0.8)
})

test_that("special cases", {
  sim <- sim_hier_data(Tn = 100, nb = 2, cps_bottom = list(50, 50), jumps = list(6, -6), seed = 1)
  hier <- new_hierarchy(sim$S, sim$levels)
  fit <- detect_cp_coupled(sim$Y, hier)
  expect_identical(fit[1:3], list(50L, 50L, integer(0))) # cancels in the total
  sim <- sim_hier_data(seed = 4)
  hier <- new_hierarchy(sim$S, sim$levels)
  expect_equal(detect_cp_coupled(sim$Y, hier, eta = 0), detect_cp_independent(sim$Y), ignore_attr = TRUE)
  a <- detect_cp_coupled(sim$Y, hier)
  expect_equal(detect_cp_coupled(sim$Y * 1e6, hier), a)
  g <- detect_cp_coupled(sim$Y, hier, cost = "gaussian")
  expect_true(all(vapply(g, function(t) all(diff(c(0, t, 120)) >= 5), NA)))
  expect_identical(detect_cp_coupled(sim$Y[1:3, ], hier, min_seg_len = 2)[[1]], integer(0))
  expect_error(detect_cp_coupled(sim$Y, hier, eta_parent = -1), "eta_parent")
  expect_warning(coupled_descent(rep(list(1:100), 4), max_iter = 1,
    model = coupled_model(sim$Y, hier, 1, 1, "mean", NULL, 5, series_penalties(sim$Y, NULL, "mean"))),
    "did not converge")
})
