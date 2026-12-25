S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)

test_that("OLS is the orthogonal projection onto coherent forecasts", {
  expect_equal(reconcile_ols(rbind(c(1, 2, 3, 10)), rbind(diag(3), 1)), rbind(c(2, 3, 4, 9)))
  set.seed(1)
  yhat <- matrix(rnorm(21), 3)
  P <- S %*% solve(crossprod(S)) %*% t(S)
  out <- reconcile_ols(yhat, S)
  expect_equal(out, yhat %*% t(P))
  expect_true(coherence_ok(out, S))
  expect_equal(reconcile_ols(out, S), out)
  expect_error(reconcile_ols(yhat[, 1:4], S), "every series")
})

test_that("bottom-up sums the bottom series", {
  expect_equal(reconcile(rbind(1:4), S), rbind(c(1:4, 3, 7, 10)))
  expect_error(reconcile(rbind(1:3), S), "bottom series")
})

test_that("structured_fit minimises its stated objective", {
  hier <- new_hierarchy(S, c(2, 2, 2, 2, 1, 1, 0))
  H <- H_from_S(S)
  b <- c(1, -2, 3, 5)
  lambda <- c(0.5, 0, 2)
  f <- function(v) 0.6 * sum((v - b)^2) + 0.4 * sum(lambda * (H %*% v)^2)
  fit <- structured_fit(hierarchy = hier, h = 1, yhatB = rbind(b), lambda = lambda, tune = FALSE)
  opt <- optim(b, f, method = "BFGS", control = list(reltol = 1e-14))
  expect_equal(as.numeric(fit$yhatB_star), opt$par, tolerance = 1e-4)
})

test_that("default tuning does not depend on units", {
  hier <- new_hierarchy(S, c(2, 2, 2, 2, 1, 1, 0))
  b <- rbind(c(1, -2, 3, 5))
  for (k in c(1e-6, 1, 1e6)) {
    expect_equal(structured_fit(hierarchy = hier, h = 1, yhatB = k * b)$yhatB_star, k * b)
  }
})
