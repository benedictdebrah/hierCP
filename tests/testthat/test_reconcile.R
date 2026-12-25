S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)
gls <- function(yhat, S, W) {
  Wi <- solve(W)
  yhat %*% t(S %*% solve(t(S) %*% Wi %*% S) %*% t(S) %*% Wi)
}
toy_residuals <- function(n = 30) {
  matrix(rnorm(n * 4), n) %*% t(S) + matrix(rnorm(n * 7), n) / 2
}
drop_attr <- function(x) structure(x, shrinkage = NULL)

test_that("every method equals its textbook formula and is coherent", {
  set.seed(1)
  yhat <- matrix(rnorm(21), 3)
  E <- toy_residuals()
  v <- colMeans(E^2)
  expect_equal(reconcile_ols(rbind(c(1, 2, 3, 10)), rbind(diag(3), 1)), rbind(c(2, 3, 4, 9)))
  expect_equal(reconcile_ols(yhat, S), gls(yhat, S, diag(7)))
  expect_equal(reconcile_forecasts(yhat, S, "wls_struct"), gls(yhat, S, diag(rowSums(S))))
  expect_equal(reconcile_forecasts(yhat, S, "wls_var", E), gls(yhat, S, diag(v)))
  mint <- reconcile_forecasts(yhat, S, "mint_shrink", E)
  k <- attr(mint, "shrinkage")
  expect_gt(k, 0)
  expect_lt(k, 1)
  W <- (1 - k) * crossprod(E) / 30 + k * diag(v)
  expect_equal(drop_attr(mint), gls(yhat, S, W))
  for (m in c("bu", "ols", "wls_struct", "wls_var", "mint_shrink")) {
    out <- drop_attr(reconcile_forecasts(yhat, S, m, E))
    expect_true(coherence_ok(out, S))
    # Coherent forecasts are unchanged.
    expect_equal(drop_attr(reconcile_forecasts(out, S, m, E)), out)
  }
})

test_that("results agree with the hts package", {
  skip_if_not_installed("hts")
  o <- c(7, 5, 6, 1:4)
  for (i in 1:10) {
    set.seed(i)
    E <- toy_residuals(sample(8:60, 1))
    f <- matrix(rnorm(21), 3)
    ref <- hts::MinT(ts(f[, o]), nodes = list(2, c(2, 2)), residual = E[, o],
                     covariance = "shr", keep = "all", algorithms = "lu")
    expect_equal(drop_attr(reconcile_forecasts(f, S, "mint_shrink", E))[, o],
                 matrix(as.numeric(ref), 3))
    ref <- hts::combinef(ts(f[, o]), nodes = list(2, c(2, 2)), keep = "all",
                         weights = 1 / colMeans(E^2)[o], algorithms = "lu")
    expect_equal(reconcile_forecasts(f, S, "wls_var", E)[, o], matrix(as.numeric(ref), 3))
  }
})

test_that("incomplete and degenerate residuals are handled", {
  set.seed(2)
  yhat <- matrix(rnorm(7), 1)
  E <- toy_residuals()
  E[1:20, 1] <- NA
  v <- colMeans(E^2, na.rm = TRUE)
  expect_equal(reconcile_forecasts(yhat, S, "wls_var", E), gls(yhat, S, diag(v)))
  expect_true(coherence_ok(drop_attr(reconcile_forecasts(yhat, S, "mint_shrink", E)), S))
  few <- E
  few[1:28, 1] <- NA
  expect_warning(out <- reconcile_forecasts(yhat, S, "mint_shrink", few), "Too few")
  expect_equal(drop_attr(out), reconcile_forecasts(yhat, S, "wls_var", few))
  E[, 2] <- 0 # fitted perfectly, so barely adjusted
  expect_equal(reconcile_forecasts(yhat, S, "wls_var", E)[2], yhat[2], tolerance = 1e-4)
  expect_equal(reconcile_forecasts(yhat, S, "wls_var", 0 * E), reconcile_ols(yhat, S))
})

test_that("inputs are checked", {
  yhat <- matrix(1, 1, 7)
  expect_error(reconcile_ols(yhat[, 1:4, drop = FALSE], S), "every series")
  expect_error(reconcile_forecasts(yhat, S, "wls_var"), "required")
  expect_error(reconcile_forecasts(yhat, S, "wls_var", matrix(1, 5, 4)), "every series")
  expect_error(reconcile_forecasts(yhat, S, "wls_var", matrix(1, 1, 7)), "at least 2")
  expect_equal(reconcile(rbind(1:4), S), rbind(c(1:4, 3, 7, 10)))
  expect_error(reconcile(rbind(1:3), S), "bottom series")
  expect_equal(reconcile_ols(matrix(2, 1, 1), matrix(1)), matrix(2, 1, 1))
})

test_that("coherence is judged relative to scale", {
  S <- rbind(diag(3), 1)
  bad <- rbind(c(1, 2, 3, 10))
  for (k in c(1e-9, 1, 1e9)) {
    expect_false(coherence_ok(k * bad, S))
    expect_true(coherence_ok(reconcile(k * rbind(c(1, 2, 3) / 7), S), S))
  }
  expect_true(coherence_ok(0 * bad, S))
})
