test_that("seasonal effects equal a joint regression on the detected segments", {
  set.seed(1)
  n <- 100
  t <- 1:n
  for (cost in c("mean", "trend")) {
    x <- rnorm(n) + 4 * sin(2 * pi * t / 7) + 8 * (t > 45) + (cost == "trend") * 0.3 * t
    d <- deseasonalise(x, 7, cost = cost)
    expect_identical(detect_cp_window(d$adjusted, cost_fun = cost_function(cost)), 45L)
    season <- factor((t - 1) %% 7)
    group <- factor(t > 45)
    ref <- if (cost == "mean") lm(x ~ season + group) else lm(x ~ season + group * t)
    b <- c(0, coef(ref)[2:7])
    expect_equal(as.numeric(d$effects), unname(b - mean(b)))
    expect_equal(d$adjusted, x - d$effects[(t - 1) %% 7 + 1])
  }
  expect_equal(deseasonalise(rep(c(1, 5, 3), 6), 3)$adjusted, rep(3, 18))
})

test_that("a huge change does not distort the seasonal effects", {
  set.seed(1)
  s <- 3 * sin(2 * pi * (1:12) / 12)
  x <- rnorm(120, sd = 0.01) + rep_len(s, 120) + 50 * (1:120 > 70)
  d <- deseasonalise(x, 12)
  expect_lt(max(abs(d$effects - s)), 0.02)
  expect_identical(detect_cp_window(d$adjusted), 70L)
})

test_that("adjustment keeps a hierarchy coherent", {
  sim <- sim_hier_data(Tn = 60, seed = 1)
  hier <- new_hierarchy(sim$S, sim$levels, colnames(sim$Y))
  Y <- (sim$Y[, 1:3] + outer(1:60, 1:3, function(t, i) i * sin(2 * pi * t / 12))) %*% t(sim$S)
  d <- deseasonalise(Y, 12, hier)
  expect_true(coherence_ok(d$adjusted, sim$S))
  expect_true(coherence_ok(d$effects, sim$S))
  expect_equal(d$effects[, 2], deseasonalise(Y[, 2], 12)$effects[, 1])
  b <- c(1e9, 0.1, 5, 1)
  expect_equal(deseasonalise(Y, 12, hier, betas = b)$effects[, 2],
               deseasonalise(Y[, 2], 12, betas = 0.1)$effects[, 1])
  expect_error(deseasonalise(Y, 12, hier, betas = 1), "one value per series")
  expect_error(deseasonalise(1:20, 12), "two full cycles")
  expect_error(deseasonalise(1:20, 1), "at least 2")
  # Too short to separate a change in every cycle from seasonality.
  expect_length(deseasonalise(rnorm(24), 12, betas = 0)$effects, 12)
  expect_null(joint_effects(rnorm(4), c(1, 2, 1, 2), 2, 1:3, FALSE))
})

test_that("trend cost equals lm, and segmentation equals exhaustive search", {
  set.seed(1)
  x <- 1e6 + 1e3 * (1:30) + rnorm(30)
  cost <- make_cost(x, segment_cost_trend)$eval
  for (ab in list(c(1, 30), c(4, 9), c(12, 14), c(29, 30), c(7, 7))) {
    t <- ab[1]:ab[2]
    ref <- if (length(t) < 3) 0 else deviance(lm(x[t] ~ t))
    expect_equal(segment_cost_trend(x, ab[1], ab[2]), ref, tolerance = 1e-6)
    expect_lt(abs(cost(ab[1] - 1, ab[2]) - ref), 1e-5)
  }
  for (i in 1:40) {
    set.seed(i)
    x <- rnorm(11) + 2 * pmax(0, 1:11 - 6) * rbinom(1, 1, 0.5) + 5 * (1:11 > 4) * rbinom(1, 1, 0.5)
    beta <- runif(1, 0.5, 6)
    m <- sample(1:4, 1)
    tau <- detect_cp_window(x, cost_fun = segment_cost_trend, beta = beta, min_seg_len = m)
    expect_equal(objective(x, tau, beta, segment_cost_trend),
                 brute_force(x, beta, segment_cost_trend, min_seg_len = m)$value)
    expect_true(all(diff(c(0, tau, 11)) >= m))
  }
})

test_that("a trend is not mistaken for changes with the trend cost", {
  set.seed(1)
  x <- 0.2 * (1:150) + rnorm(150)
  expect_gt(length(detect_cp_window(x)), 3)
  expect_identical(detect_cp_window(x, cost_fun = segment_cost_trend), integer(0))
  y <- x + 5 * (1:150 > 90)
  expect_identical(detect_cp_window(y, cost_fun = segment_cost_trend), 90L)
  expect_equal(noise_ar1(x), noise_ar1(x - 0.2 * (1:150))) # penalty ignores trend
  sim <- sim_hier_data(Tn = 100, cps_bottom = list(50, 50, 50), jumps = 8, seed = 1)
  Y <- sim$Y + outer(1:100, c(1, 1, 1, 3)) * 0.1
  hier <- new_hierarchy(sim$S, sim$levels)
  for (f in list(detect_cp_topdown, detect_cp_bottomup, detect_cp_coupled)) {
    expect_equal(f(Y, hier, cost = "trend"), rep(list(50L), 4), ignore_attr = TRUE)
  }
})

test_that("fit_forecast removes and restores seasonality at the right phase", {
  hier <- toy_hierarchy()
  s <- cbind(c(4, -1, -3, 0), c(0, 2, -5, 3))
  B <- cbind(rep(c(10, 30), c(20, 21)), 7) + s[(0:40) %% 4 + 1, ]
  Y <- cbind(B, rowSums(B))
  # Times 42 to 47 are in seasons 2, 3, 4, 1, 2, 3.
  phase <- c(2, 3, 4, 1, 2, 3)
  set.seed(1)
  noisy <- B + rnorm(82, sd = 0.01)
  noisy <- cbind(noisy, rowSums(noisy))
  for (r in c("sum", "mint", "none")) {
    fit <- fit_forecast(noisy, hier, h = 6, period = 4, base_model = "mean", reconciliation = r)
    expect_identical(fit$taus$A, 20L)
    expect_lt(max(abs(fit$ytilde[, 1:2] - rep(c(30, 7), each = 6) - s[phase, ])), 0.05)
    if (r != "none") expect_true(coherence_ok(fit$ytilde, hier$S))
  }
  d <- deseasonalise(noisy, 4, hier)
  adj <- fit_forecast(d$adjusted, hier, h = 6, base_model = "mean")
  both <- fit_forecast(noisy, hier, h = 6, period = 4, base_model = "mean")
  expect_equal(both$ytilde, adj$ytilde + d$effects[phase, ])
  expect_identical(both$taus, adj$taus)
})

test_that("strategy none uses the whole series", {
  set.seed(1)
  Y <- toy_data()
  fit <- fit_forecast(Y, toy_hierarchy(), h = 1, strategy = "none", base_model = "mean")
  expect_equal(as.numeric(fit$ytilde), colMeans(Y))
  expect_identical(lengths(fit$taus, use.names = FALSE), c(0L, 0L, 0L))
})

test_that("belt law and seasonality: Seatbelts data", {
  Y <- matrix(Seatbelts[, c("drivers", "front", "rear")], ncol = 3)
  b <- function(x) cp_penalty(x, "trend", autocorrelation = TRUE)
  hier <- new_hierarchy(rbind(diag(3), 1), c(1, 1, 1, 0))
  Y <- deseasonalise(cbind(Y, rowSums(Y)), 12, hier, cost = "trend", betas = b)$adjusted
  taus <- detect_cp_independent(Y, cost = "trend", betas = b)
  law <- vapply(taus, function(t) 169L %in% t, NA) # law from month 170
  expect_identical(law, c(TRUE, TRUE, FALSE, TRUE))
})
