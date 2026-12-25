test_that("pipeline forecasts the last regime and sums it", {
  set.seed(1)
  Y <- toy_data()
  fit <- fit_forecast(Y, toy_hierarchy(), h = 4, strategy = "independent",
                      betas = 2 * log(60) * c(1, 1, 2), base_model = "mean")
  a <- mean(Y[31:60, 1])
  b <- mean(Y[, 2])
  expect_equal(fit$ytilde, matrix(rep(c(a, b, a + b), each = 4), 4,
                                  dimnames = list(NULL, c("A", "B", "Total"))))
  expect_identical(fit$models, c("mean", "mean", NA))
})

test_that("changepoints and base model affect the forecasts", {
  set.seed(1)
  Y <- toy_data()
  f <- function(...) fit_forecast(Y, toy_hierarchy(), h = 2, strategy = "independent", ...)$ytilde
  none <- f(betas = rep(1e9, 3), base_model = "mean")
  some <- f(betas = rep(10, 3), base_model = "mean")
  expect_equal(none[[1, "A"]], mean(Y[, 1]))
  expect_gt(some[[1, "A"]] - none[[1, "A"]], 2)
  Y <- cbind(1:60, 2 * (1:60), 3 * (1:60))
  expect_false(isTRUE(all.equal(f(betas = rep(1e9, 3), base_model = "mean"),
                                f(betas = rep(1e9, 3), base_model = "arima"))))
})

test_that("all strategies and reconciliation methods run", {
  set.seed(1)
  Y <- toy_data()
  hier <- toy_hierarchy()
  for (s in c("topdown", "bottomup", "independent")) {
    fit <- fit_forecast(Y, hier, h = 2, strategy = s, base_model = "mean")
    expect_true(coherence_ok(fit$ytilde, hier$S))
  }
  g <- function(r) {
    fit_forecast(Y, hier, h = 2, strategy = "independent", base_model = "mean",
                 betas = c(10, 1e9, 1e9), reconciliation = r)$ytilde
  }
  base <- g("none")
  expect_identical(dim(base), c(2L, 3L))
  expect_false(coherence_ok(base, hier$S))
  expect_equal(unname(g("ols")), unname(reconcile_ols(base, hier$S)))
  expect_true(coherence_ok(g("ols"), hier$S))
})

test_that("unknown options and mismatched data are rejected", {
  set.seed(1)
  Y <- toy_data()
  hier <- toy_hierarchy()
  expect_error(fit_forecast(Y, hier, strategy = "mint"), "should be one of")
  expect_error(fit_forecast(Y, hier, reconciliation = "mint"), "should be one of")
  expect_error(fit_forecast(Y[, 1:2], hier), "3 series")
  expect_error(fit_forecast(Y, hier, h = 0), "positive integer")
  expect_error(fit_forecast(Y, hier, betas = 1:3), "independent")
})

test_that("a hierarchy with a single series works", {
  set.seed(123)
  hier <- new_hierarchy(matrix(1, 1, 1), 0, "series1")
  fit <- fit_forecast(matrix(rnorm(50), ncol = 1), hier, h = 5, strategy = "independent",
                      betas = 2 * log(50))
  expect_identical(fit$taus[[1]], integer(0))
  expect_identical(dim(fit$ytilde), c(5L, 1L))
})
