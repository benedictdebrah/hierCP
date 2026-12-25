test_that("scaled errors match hand calculation", {
  train <- c(1, 3, 2, 4) # absolute differences 2, 1, 2
  expect_equal(MASE(c(5, 4), c(4, 6), train = train), 1.5 / (5 / 3))
  expect_equal(RMSSE(c(5, 4), c(4, 6), train = train), sqrt(2.5 / 3))
  expect_equal(AMSE(c(5, 4), c(4, 6), train = train), 0.5 / (5 / 3))
  expect_equal(MASE(5, 4, s = 2, train = train), 1)
  expect_error(MASE(5, 4), "train")
  expect_error(MASE(1:2, 1, train = train), "length")
  expect_error(MASE(5, 4, s = 4, train = train), "more than")
})

test_that("changepoints are matched one to one", {
  acc <- function(...) as.list(cp_accuracy(..., n = 200))
  dup <- acc(48:52, 50)
  expect_equal(dup[c("precision", "recall", "f1")], list(precision = 0.2, recall = 1, f1 = 1 / 3))
  a <- acc(c(48, 50, 80), c(50, 120))
  expect_equal(unlist(a, use.names = FALSE), c(3, 1 / 3, 1 / 2, 0.4, 40))
  # A late first match must not block the second.
  expect_equal(acc(c(47, 54), c(50, 58))$recall, 1)
  expect_equal(unlist(acc(integer(0), integer(0)), use.names = FALSE), c(0, 1, 1, 1, 0))
  expect_equal(unlist(acc(integer(0), 50), use.names = FALSE), c(0, 1, 0, 0, 200))
  expect_equal(unlist(acc(50, integer(0)), use.names = FALSE), c(1, 0, 1, 0, 200))
  expect_equal(acc(50, 60)$f1, 0)
})

test_that("rolling_origin equals a manual loop and ignores the future", {
  sim <- sim_hier_data(Tn = 60, seed = 2)
  hier <- new_hierarchy(sim$S, sim$levels, colnames(sim$Y))
  ro <- function(Y) rolling_origin(Y, hier, h = 2, initial = 50, step = 4, base_model = "mean")
  out <- ro(sim$Y)
  expect_equal(out$origins, c(50, 54, 58))
  e <- lapply(out$origins, function(o) {
    sim$Y[o + 1:2, ] - fit_forecast(sim$Y[1:o, ], hier, h = 2, base_model = "mean")$ytilde
  })
  expect_equal(unname(out$errors[2, , ]), unname(e[[2]]))
  scaled <- Map(function(e, o) e[, 4] / mean(abs(diff(sim$Y[1:o, 4]))), e, out$origins)
  expect_equal(out$accuracy$MASE[4], mean(abs(unlist(scaled))))
  expect_equal(out$accuracy$AMSE[4], abs(mean(unlist(scaled))))
  root <- Map(function(e, o) e[, 4]^2 / mean(diff(sim$Y[1:o, 4])^2), e, out$origins)
  expect_equal(out$accuracy$RMSSE[4], sqrt(mean(unlist(root))))

  changed <- sim$Y
  changed[53:60, ] <- changed[53:60, ] * 10
  expect_identical(ro(changed)$errors[1, , ], out$errors[1, , ])
  expect_error(rolling_origin(sim$Y, hier, h = 5, initial = 58), "evaluation period")
  expect_error(rolling_origin(sim$Y, hier, initial = 10, s = 12), "larger than")
})

test_that("noise variance and penalty scale correctly", {
  set.seed(1)
  x <- rnorm(50000, sd = 3)
  expect_equal(noise_variance(x), 9, tolerance = 0.05)
  expect_equal(noise_variance(x + rep(c(0, 100), each = 25000)), noise_variance(x), tolerance = 0.01)
  expect_equal(cp_penalty(10 * x), 100 * cp_penalty(x))
  expect_equal(cp_penalty(x), 2.5 * noise_variance(x) * log(50000))
  expect_equal(cp_penalty(x, "gaussian"), 3 * log(50000))
  expect_equal(cp_penalty(x, multiplier = 4) / cp_penalty(x, multiplier = 2), 2)
  expect_error(cp_penalty(x, multiplier = 0), "multiplier")
  sparse <- replace(numeric(50), c(10, 30), 1) # most differences are 0
  expect_equal(noise_variance(sparse), var(diff(sparse)) / 2)
  expect_identical(detect_cp_window(rep(0.1, 100)), integer(0))
  expect_identical(detect_cp_window(5), integer(0))
})

test_that("default penalties control false positives for independent noise", {
  skip_on_cran()
  set.seed(1)
  rate <- function(cost) mean(replicate(200, length(detect_cp_window(5 + 2 * rnorm(200), cost_fun = cost)) > 0))
  expect_lt(rate(segment_cost_mean), 0.08)
  expect_lt(rate(segment_cost_gaussian), 0.08)
})

test_that("autocorrelation-aware penalty", {
  set.seed(1)
  x <- as.numeric(arima.sim(list(ar = 0.6), 20000))
  expect_equal(noise_ar1(x), 0.6, tolerance = 0.05)
  # Long-run variance of an AR(1) process with unit innovations: 1 / (1 - phi)^2.
  expect_equal(cp_penalty(x, autocorrelation = TRUE), 2.5 * log(20000) / 0.4^2, tolerance = 0.15)
  expect_equal(cp_penalty(x, "gaussian", autocorrelation = TRUE), 3 * log(20000) * 4, tolerance = 0.15)
  shifted <- x + rep(c(0, 50), each = 10000)
  expect_equal(noise_ar1(shifted), noise_ar1(x), tolerance = 0.01)
  expect_equal(noise_ar1(1e6 * x), noise_ar1(x))
  expect_identical(noise_ar1(rep(1, 10)), 0)
  expect_identical(noise_ar1(1:3), 0)
  expect_identical(noise_ar1(rep(c(1, -1), 20)), 0) # negative autocorrelation
  y <- c(1, 5, 2, 8, 3, 9, 1)
  expect_identical(cp_penalty(y, autocorrelation = TRUE), cp_penalty(y)) # phi = 0
})

test_that("autocorrelation-aware penalty reduces false positives", {
  skip_on_cran()
  set.seed(1)
  false <- rowMeans(replicate(100, {
    x <- as.numeric(arima.sim(list(ar = 0.6), 200))
    c(length(detect_cp_window(x)),
      length(detect_cp_window(x, beta = cp_penalty(x, autocorrelation = TRUE)))) > 0
  }))
  expect_gt(false[1], 0.9)
  expect_lt(false[2], 0.15)
})
