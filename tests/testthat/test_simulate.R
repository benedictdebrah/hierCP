test_that("seed reproduces data and leaves the generator alone", {
  expect_identical(sim_hier_data(seed = 1), sim_hier_data(seed = 1))
  set.seed(9)
  a <- runif(1)
  set.seed(9)
  sim_hier_data(seed = 1)
  expect_identical(runif(1), a)
  expect_false(identical(sim_hier_data()$Y, sim_hier_data()$Y))
  old <- .Random.seed
  rm(".Random.seed", envir = globalenv())
  sim_hier_data(seed = 1)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  assign(".Random.seed", old, envir = globalenv())
})

test_that("means and changepoints are exactly as requested", {
  sim <- sim_hier_data(Tn = 10, nb = 2, cps_bottom = list(c(3, 7), 7), noise = 0,
                       jumps = list(c(2, -5), 5))
  a <- rep(c(0, 2, -3), c(3, 4, 3))
  b <- rep(c(0, 5), c(7, 3))
  expect_equal(unname(sim$Y), cbind(a, b, a + b), ignore_attr = TRUE)
  expect_equal(sim$Y, sim$means)
  expect_identical(sim$cps, list(B1 = c(3L, 7L), B2 = 7L, Total = 3L)) # cancels at 7
  expect_identical(sim_hier_data(nb = 5, seed = 1)$cps[[5]], 60L)
})

test_that("noise has the stated standard deviation, rho and phi", {
  sim <- sim_hier_data(Tn = 20000, nb = 2, cps_bottom = list(NULL, NULL), noise = c(1, 3),
                       rho = 0.6, phi = 0.5, seed = 1)
  B <- sim$Y[, 1:2]
  expect_equal(unname(apply(B, 2, sd)), c(1, 3), tolerance = 0.05)
  expect_equal(cor(B)[1, 2], 0.6, tolerance = 0.05)
  expect_equal(cor(B[-1, 1], B[-20000, 1]), 0.5, tolerance = 0.05)
})

test_that("other hierarchies and invalid arguments are handled", {
  S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)
  sim <- sim_hier_data(Tn = 40, S = S, levels = c(2, 2, 2, 2, 1, 1, 0), seed = 1)
  expect_identical(dim(sim$Y), c(40L, 7L))
  expect_true(coherence_ok(sim$Y, S))
  expect_error(sim_hier_data(cps_bottom = list(1, 2)), "one element")
  expect_error(sim_hier_data(Tn = 50, cps_bottom = list(50, 1, 2)), "Tn - 1")
  expect_error(sim_hier_data(jumps = list(1, 1, 1)), "match")
  expect_error(sim_hier_data(rho = 1), "rho")
  expect_error(sim_hier_data(phi = 1), "phi")
  expect_error(sim_hier_data(noise = -1), "noise")
})
