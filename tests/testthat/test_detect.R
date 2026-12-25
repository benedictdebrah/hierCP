test_that("an obvious change is found at the right place", {
  set.seed(1)
  x <- c(rnorm(50), rnorm(50, 1000))
  expect_identical(detect_cp_window(x, beta = 2 * log(100)), 50L)
  expect_identical(detect_cp_window(x, cost_fun = segment_cost_gaussian, beta = 20), 50L)
})

test_that("long stable series are not cut into short segments", {
  set.seed(1)
  x <- c(rnorm(100), rnorm(100, 3))
  expect_identical(detect_cp_window(x, beta = 2 * log(200)), 100L)
  expect_identical(detect_cp_window(rep(3, 200)), integer(0))
})

test_that("result is optimal: exhaustive search", {
  for (i in 1:60) {
    set.seed(i)
    n <- 10
    x <- rnorm(n) + rep(rnorm(2, 0, 2), each = 5)
    beta <- runif(1, 0.3, 3)
    m <- sample(1:3, 1)
    tau <- detect_cp_window(x, beta = beta, min_seg_len = m)
    expect_equal(objective(x, tau, beta), brute_force(x, beta, min_seg_len = m)$value)
    expect_true(all(diff(c(0, tau, n)) >= m))
  }
})

test_that("position penalties and max_cp are optimal: exhaustive search", {
  for (i in 1:60) {
    set.seed(i)
    x <- rnorm(10) + rep(rnorm(2, 0, 3), each = 5)
    p <- sample(c(0, 0.5, 2, 8, Inf), 9, replace = TRUE)
    pen <- function(t) p[t]
    m <- sample(1:3, 1)
    k <- sample(1:3, 1)
    a <- detect_cp_window(x, beta = 0.5, extra_penalty = pen, min_seg_len = m)
    expect_equal(objective(x, a, 0.5, pen = pen),
                 brute_force(x, 0.5, pen = pen, min_seg_len = m)$value)
    b <- detect_cp_window(x, beta = 0.5, extra_penalty = pen, min_seg_len = m, max_cp = k)
    expect_lte(length(b), k)
    expect_equal(objective(x, b, 0.5, pen = pen),
                 brute_force(x, 0.5, pen = pen, min_seg_len = m, max_cp = k)$value)
  }
})

test_that("Gaussian cost is optimal, with and without pruning", {
  for (i in 1:40) {
    set.seed(i)
    x <- rnorm(10, sd = rep(c(1, 5), each = 5))
    beta <- runif(1, 1, 6)
    m <- sample(2:3, 1)
    tau <- detect_cp_window(x, beta = beta, cost_fun = segment_cost_gaussian, min_seg_len = m)
    expect_equal(objective(x, tau, beta, segment_cost_gaussian),
                 brute_force(x, beta, segment_cost_gaussian, min_seg_len = m)$value,
                 tolerance = 1e-6)
  }
})

test_that("a user-supplied cost gives the same answer as the built-in one", {
  set.seed(3)
  x <- rnorm(60) + rep(c(0, 3, 1), each = 20)
  f <- function(x, a, b) sum((x[a:b] - mean(x[a:b]))^2)
  expect_identical(detect_cp_window(x, cost_fun = f, beta = 8), detect_cp_window(x, beta = 8))
  expect_gt(length(detect_cp_window(x, beta = 8)), 0)
  expect_error(detect_cp_window(x, cost_fun = f), "required")
})

test_that("results agree with the changepoint package", {
  skip_if_not_installed("changepoint")
  for (i in 1:50) {
    set.seed(i)
    n <- sample(50:150, 1)
    x <- rnorm(n) + rep(rnorm(5, 0, 3), length.out = n)[order(rep(1:5, length.out = n))]
    beta <- 2 * log(n)
    ref <- suppressWarnings(changepoint::cpt.mean(
      x, penalty = "Manual", pen.value = beta, method = "PELT", minseglen = 1))
    expect_equal(detect_cp_window(x, beta = beta), as.integer(changepoint::cpts(ref)))
    ref <- suppressWarnings(changepoint::cpt.meanvar(
      x, penalty = "Manual", pen.value = 2 * beta, method = "PELT", minseglen = 5))
    expect_equal(detect_cp_window(x, beta = 2 * beta, cost_fun = segment_cost_gaussian,
                                  min_seg_len = 5),
                 as.integer(changepoint::cpts(ref)))
  }
})

test_that("detection does not depend on the level of the series", {
  for (cost in list(segment_cost_mean, segment_cost_gaussian)) {
    set.seed(2)
    x <- rnorm(200) + rep(c(0, 3), each = 100)
    ref <- detect_cp_window(x, beta = 15, cost_fun = cost)
    for (level in c(10, 1e3, 1e6)) {
      expect_identical(detect_cp_window(x + level, beta = 15, cost_fun = cost), ref)
    }
  }
  set.seed(2)
  x <- rnorm(100, sd = rep(c(1, 4), each = 50))
  expect_identical(detect_cp_window(x * 1e-4, cost_fun = segment_cost_gaussian, beta = 15),
                   detect_cp_window(x, cost_fun = segment_cost_gaussian, beta = 15))
})

test_that("cost functions agree with each other", {
  x <- c(1, 2, 4, 8)
  expect_equal(segment_cost_mean(x, 1, 4), 28.75)
  expect_equal(segment_cost_mean_fast(cumsum(x), cumsum(x^2), 2, 4), segment_cost_mean(x, 2, 4))
  expect_equal(segment_cost_gaussian_fast(cumsum(x), cumsum(x^2), 1, 4),
               segment_cost_gaussian(x, 1, 4))
})

test_that("invalid input is rejected", {
  expect_error(detect_cp_window(c(1, NA, 3)), "missing")
  expect_error(detect_cp_window(1:10, beta = -1), "beta")
  expect_error(detect_cp_window(1:10, cost_fun = segment_cost_gaussian, min_seg_len = 1), "at least 2")
  expect_error(detect_cp_window(1:10, extra_penalty = function(t) NA), "extra_penalty")
  expect_warning(detect_cp_window(1:10, w = 5), "deprecated")
  expect_identical(detect_cp_window(5), integer(0))
})

test_that("independent detection treats each series separately", {
  set.seed(1)
  Y <- toy_data()
  taus <- detect_cp_independent(Y, betas = 2 * log(60) * c(1, 1, 2))
  expect_length(taus, 3)
  expect_identical(taus[[1]], 30L)
  expect_identical(taus[[2]], integer(0))
  expect_identical(taus[[3]], 30L)
  expect_error(detect_cp_independent(Y, betas = 1), "one value per series")
})

test_that("hierarchical strategies find a large shared change", {
  set.seed(1)
  Y <- toy_data()
  for (f in list(detect_cp_topdown, detect_cp_bottomup)) {
    taus <- f(Y, toy_hierarchy())
    expect_length(taus, 3)
    expect_true(30L %in% taus[[1]])
    expect_true(30L %in% taus[[3]])
  }
})
