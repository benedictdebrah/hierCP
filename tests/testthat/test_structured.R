# Two bottoms whose totals are the only upper series unless stated otherwise.
S3 <- rbind(diag(3), c(1, 1, 0), 1)
hier3 <- new_hierarchy(S3, c(2, 2, 2, 1, 0))
ar_data <- function(n = 60, seed = 1) {
  sim_hier_data(Tn = n, S = S3, levels = c(2, 2, 2, 1, 0), phi = 0.5,
                cps_bottom = list(NULL, NULL, NULL), seed = seed)$Y + 5 * rep(c(1, 1, 1, 2, 3), each = n)
}

# The documented objective, written out directly with uncentred regressors.
eq35 <- function(theta, YB, H, starts, order, lambda) {
  n <- nrow(YB)
  E <- matrix(NA, n, ncol(YB))
  for (i in seq_len(ncol(YB))) {
    cf <- theta[(i - 1) * (order + 1) + seq_len(order + 1)]
    for (t in (starts[i] + order + 1):n) {
      E[t, i] <- YB[t, i] - cf[1] - sum(cf[-1] * YB[t - seq_len(order), i])
    }
  }
  common <- (max(starts) + order + 1):n
  U <- E[common, , drop = FALSE] %*% t(H)
  sum(E^2, na.rm = TRUE) + sum(U^2 %*% lambda)
}

test_that("coefficients minimise the stated objective, equal or unequal segments", {
  Y <- ar_data()
  H <- H_from_S(S3)
  for (starts in list(c(0, 0, 0), c(0, 20, 35))) {
    for (order in 1:2) {
      lambda <- c(0.7, 2)
      taus <- lapply(starts, function(s) if (s > 0) s else integer(0))
      fit <- structured_fit(Y, hier3, h = 1, lambda = lambda, order = order, taus = taus)
      theta <- unlist(fit$coefficients)
      f <- function(th) eq35(th, Y[, 1:3], H, starts, order, lambda)
      best <- f(theta)
      # The objective is a strictly convex quadratic: a zero gradient suffices.
      grad <- vapply(seq_along(theta), function(k) {
        d <- replace(numeric(length(theta)), k, 1e-4)
        (f(theta + d) - f(theta - d)) / 2e-4
      }, numeric(1))
      expect_lt(max(abs(grad)), 1e-5 * best)
    }
  }
})

test_that("lambda = 0 gives separate least squares fits", {
  Y <- ar_data()
  fit <- structured_fit(Y, hier3, h = 2, lambda = 0, taus = list(NULL, 20, NULL))
  x <- Y[21:60, 2]
  ols <- unname(coef(lm(x[-1] ~ x[-40])))
  expect_equal(fit$coefficients[[2]], ols)
  f1 <- ols[1] + ols[2] * x[40]
  expect_equal(fit$yhatB_star[, 2], c(f1, ols[1] + ols[2] * f1))
  expect_identical(fit$yhatB, fit$yhatB_star)
  expect_true(coherence_ok(fit$ytilde, S3))
})

test_that("regularization has no effect with common regressors, and has one otherwise", {
  Y <- ar_data()
  none <- list(NULL, NULL, NULL)
  a <- structured_fit(Y, hier3, h = 1, lambda = 5, order = 0, taus = none)
  expect_equal(a$yhatB_star, a$yhatB)
  expect_equal(as.numeric(a$yhatB), unname(colMeans(Y[, 1:3])))
  b <- structured_fit(Y, hier3, h = 1, lambda = 5, order = 1, taus = none)
  expect_gt(max(abs(b$yhatB_star - b$yhatB)), 1e-3)
  # Different segments suffice, even without lags.
  d <- structured_fit(Y, hier3, h = 1, lambda = 5, order = 0, taus = list(NULL, 40, NULL))
  expect_gt(max(abs(d$yhatB_star - d$yhatB)), 1e-3)
})

test_that("forecasts follow units and level", {
  Y <- ar_data()
  f <- function(Y) structured_fit(Y, hier3, h = 2)
  a <- f(Y)
  b <- f(Y * 1e-5)
  expect_equal(b$ytilde, a$ytilde * 1e-5)
  expect_identical(b$lambda, a$lambda)
  shifted <- Y + 1e5 * rep(c(1, 1, 1, 2, 3), each = nrow(Y))
  expect_equal(structured_fit(shifted, hier3, 1, lambda = 1, taus = rep(list(NULL), 3))$ytilde -
                 1e5 * rep(c(1, 1, 1, 2, 3)),
               structured_fit(Y, hier3, 1, lambda = 1, taus = rep(list(NULL), 3))$ytilde,
               tolerance = 1e-5)
})

test_that("constant, short and single-series cases work", {
  Y <- ar_data()
  Y[, 1] <- 0.1
  Y <- Y[, 1:3] %*% t(S3)
  fit <- structured_fit(Y, hier3, h = 2, lambda = 1, order = 2, taus = list(NULL, 59, 56))
  expect_equal(fit$yhatB[, 1], c(0.1, 0.1)) # lambda = 0
  expect_true(all(is.finite(fit$ytilde)))
  expect_identical(lengths(fit$coefficients), c(1L, 1L, 1L))
  one <- new_hierarchy(matrix(1), 0)
  x <- matrix(Y[, 2])
  expect_equal(dim(structured_fit(x, one, h = 3)$ytilde), c(3L, 1L))
  expect_error(structured_fit(Y, hier3, 1, lambda = -1), "non-negative")
  expect_error(structured_fit(Y, hier3, 1, lambda = 1:3), "one per upper")
  expect_error(structured_fit(Y, hier3, 1, order = 0.5), "order")
})

test_that("validation uses only past data and picks the smallest loss", {
  Y <- ar_data(80)
  seen <- list()
  detect <- function(Y) {
    seen[[length(seen) + 1]] <<- Y
    detect_cp_independent(Y)
  }
  fit <- structured_fit(Y, hier3, h = 4, detect = detect, taus = rep(list(NULL), 3),
                        n_origins = 3)
  expect_identical(vapply(seen, nrow, 1L), c(76L, 72L, 68L))
  for (past in seen) expect_identical(past, Y[seq_len(nrow(past)), ])
  v <- fit$validation
  expect_identical(fit$lambda, rep(v$lambda[which.min(v$loss)], 2))

  # Recompute one loss by hand.
  loss <- mean(vapply(c(76, 72, 68), function(o) {
    past <- Y[1:o, ]
    fc <- structured_fit(past, hier3, h = 4, lambda = 1)$ytilde
    mean(colMeans((Y[o + 1:4, ] - fc)^2) / apply(past, 2, noise_variance))
  }, numeric(1)))
  expect_equal(v$loss[v$lambda == 1], loss)
  expect_warning(short <- structured_fit(Y[1:15, ], hier3, h = 4), "Too few")
  expect_identical(short$lambda, c(0, 0))
})

test_that("chosen lambda never gives explosive forecasts", {
  # Replicate 56 of the cancelling scenario in data-raw/simulation_forecast.R,
  # where a coefficient above 1 made the forecast error 2000 times too large.
  S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)
  hier <- new_hierarchy(S, c(2, 2, 2, 2, 1, 1, 0))
  cps <- list(170, 170, NULL, NULL)
  sim <- sim_hier_data(206, S = S, levels = c(2, 2, 2, 2, 1, 1, 0), cps_bottom = cps,
                       jumps = list(3, -3, NULL, NULL), noise = c(1, 1, 2, 3), rho = 0.3,
                       phi = 0.5, seed = 1856)
  taus <- sim$cps
  detect <- function(Y) lapply(taus, function(t) t[t < nrow(Y)])
  fit <- structured_fit(sim$Y[1:200, ], hier, h = 6, taus = taus, detect = detect)
  expect_true(all(vapply(fit$coefficients, function(a) all(abs(a[-1]) < 1), NA)))
  expect_lt(max(abs(fit$ytilde - sim$means[201:206, ]) / rowSums(S)[col(fit$ytilde)]), 6)
  v <- fit$validation
  if (which.min(v$loss) != which(v$lambda == fit$lambda[1])) {
    expect_warning(structured_fit(sim$Y[1:200, ], hier, h = 6, taus = taus,
                                  lambda = v$lambda[which.min(v$loss)]), "explosive")
  }
})

test_that("explosive separate fits are reduced to a lower order", {
  expect_true(is_stationary(c(0.5, 0.3)))
  expect_false(is_stationary(1.01))
  expect_false(is_stationary(c(0.7, 0.5)))
  expect_true(is_stationary(numeric(0)))
  x <- 1.1^(1:30)
  one <- new_hierarchy(matrix(1), 0)
  fit <- structured_fit(matrix(x), one, h = 2, taus = list(integer(0)))
  expect_length(fit$coefficients[[1]], 1)
})
