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
  expect_error(fit_forecast(Y, hier, strategy = "nonsense"), "should be one of")
  expect_error(fit_forecast(Y, hier, reconciliation = "nonsense"), "should be one of")
  expect_error(fit_forecast(Y[, 1:2], hier), "3 series")
  expect_error(fit_forecast(Y, hier, h = 0), "positive integer")
  for (s in c("independent", "topdown", "bottomup")) {
    expect_error(fit_forecast(Y, hier, strategy = s, betas = 1), "one value per series")
  }
  Y[1, 3] <- 1e3
  expect_warning(fit_forecast(Y, hier, h = 1, base_model = "mean"), "not the sums")
})

test_that("every reconciliation method uses the base forecasts and residuals", {
  set.seed(1)
  Y <- toy_data()
  hier <- toy_hierarchy()
  f <- function(r, ...) fit_forecast(Y, hier, h = 2, base_model = "mean", reconciliation = r, ...)
  taus <- f("none")$taus
  expect_identical(unname(taus), list(30L, integer(0), 30L))
  E <- sapply(1:3, function(j) {
    x <- last_segment(Y[, j], taus[[j]])
    c(rep(NA, 60 - length(x)), x - mean(x))
  })
  base <- f("none")$ytilde
  for (m in c("wls_struct", "wls_var", "mint")) {
    ref <- reconcile_forecasts(base, hier$S, if (m == "mint") "mint_shrink" else m, E)
    expect_equal(f(m)$ytilde, ref, ignore_attr = TRUE)
  }
  s <- f("structured", lambda = 1, order = 1)
  expect_equal(s$ytilde, structured_fit(Y, hier, 2, lambda = 1, taus = taus)$ytilde)
  expect_identical(s$models, c("ar(1)", "ar(1)", NA))
  expect_identical(s$lambda, 1)
})

test_that("penalties apply to every strategy", {
  set.seed(1)
  Y <- toy_data()
  for (s in c("independent", "topdown", "bottomup")) {
    fit <- fit_forecast(Y, toy_hierarchy(), h = 1, strategy = s, betas = rep(1e9, 3), base_model = "mean")
    expect_identical(lengths(fit$taus, use.names = FALSE), c(0L, 0L, 0L))
  }
})

test_that("residual-based methods refuse XGBoost", {
  skip_if_not_installed("xgboost")
  set.seed(1)
  expect_error(fit_forecast(toy_data(), toy_hierarchy(), h = 1, base_model = "xgboost",
                            reconciliation = "mint"), "residuals")
})

test_that("a hierarchy with a single series works", {
  set.seed(123)
  hier <- new_hierarchy(matrix(1, 1, 1), 0, "series1")
  fit <- fit_forecast(matrix(rnorm(50), ncol = 1), hier, h = 5, strategy = "independent",
                      betas = 2 * log(50))
  expect_identical(fit$taus[[1]], integer(0))
  expect_identical(dim(fit$ytilde), c(5L, 1L))
})

test_that("betas may be a function, and all strategies use it", {
  set.seed(1)
  Y <- toy_data()
  f <- function(x) cp_penalty(x, multiplier = 4)
  for (s in c("independent", "topdown", "bottomup", "coupled")) {
    a <- fit_forecast(Y, toy_hierarchy(), h = 1, strategy = s, betas = f, base_model = "mean")
    b <- fit_forecast(Y, toy_hierarchy(), h = 1, strategy = s, betas = apply(Y, 2, f), base_model = "mean")
    expect_identical(a, b)
    expect_true(coherence_ok(a$ytilde, toy_hierarchy()$S))
  }
})

test_that("a last segment of one or two observations does not break MinT or WLS", {
  set.seed(1)
  for (k in 1:2) {
    A <- rnorm(60) + 30 * (seq_len(60) > 60 - k)
    Y <- cbind(A, B = rnorm(60))
    Y <- cbind(Y, rowSums(Y))
    for (r in c("mint", "wls_var")) {
      fit <- fit_forecast(Y, toy_hierarchy(), h = 2, base_model = "mean", reconciliation = r,
                          betas = function(x) cp_penalty(x, multiplier = 5))
      expect_identical(fit$taus$A, 60L - as.integer(k))
      # The variance comes from all segments of A, so A is not treated as exact.
      E <- cbind(A - ave(A, seq_len(60) > 60 - k), Y[, 2] - mean(Y[, 2]),
                 Y[, 3] - ave(Y[, 3], seq_len(60) > 60 - k))
      ref <- reconcile_forecasts(fit$base, toy_hierarchy()$S, if (r == "mint") "mint_shrink" else r, E)
      expect_equal(fit$ytilde, ref, ignore_attr = TRUE)
    }
  }
})
