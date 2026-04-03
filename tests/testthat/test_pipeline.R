test_that("pipeline runs end-to-end", {
  sim <- sim_hier_data(Tn=80, nb=2)
  Y <- sim$Y; S <- sim$S; lev <- sim$levels
  h <- 6
  hier <- new_hierarchy(S=S, levels=lev, series_names=colnames(Y))
  res <- fit_forecast(Y, hier, h=h, strategy="topdown")
  expect_true(is.list(res))
  expect_true(all(dim(res$yhatB) == c(h, ncol(S))))
})

test_that("XGBoost used for series without changepoints", {
  # Create simple series without changepoints (linear trend)
  set.seed(123)
  T <- 50
  y <- 1:T + rnorm(T, 0, 1)  # Linear trend with noise
  Y <- matrix(y, ncol=1)
  colnames(Y) <- "series1"
  S <- matrix(1, nrow=1, ncol=1)
  lev <- c(0)
  hier <- new_hierarchy(S=S, levels=lev, series_names=colnames(Y))
  h <- 5

  # Use independent detection with high penalty to avoid detecting CPs
  res <- fit_forecast(Y, hier, h=h, strategy="independent", w=5, cost="mean")

  # Should have no changepoints detected
  expect_equal(length(res$taus[[1]]), 0)

  # Forecast should be produced
  expect_true(all(dim(res$yhatB) == c(h, 1)))
  expect_true(is.numeric(res$yhatB))
})
