test_that("hierarchy helpers describe the structure", {
  S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), 1)
  hier <- new_hierarchy(S, c(2, 2, 2, 2, 1, 1, 0))
  expect_identical(hier$names, paste0("y", 1:7))
  expect_equal(H_from_S(S), S[5:7, ])
  expect_error(H_from_S(t(S)), "at least as many rows")
  map <- get_parent_child_map(hier)
  expect_identical(map$parents[[3]], 6L)
  expect_identical(map$children[[7]], 5:6)
  expect_error(new_hierarchy(S, 1:3), "levels")
})

test_that("misalignment sums nearest distances and is directional", {
  expect_equal(misalignment_R(10, c(10, 50, 90)), 120)
  expect_equal(misalignment_R(c(10, 50, 90), 10), 0)
  expect_equal(misalignment_R(integer(0), 5), 0)
})

test_that("error metrics follow their stated formulas", {
  y <- c(1, 3, 2, 4)
  f <- c(1, 2, 2, 3)
  expect_equal(MASE(y, f), 0.5 / (5 / 3))
  expect_equal(RMSSE(y, f), sqrt(0.5 / 3))
  expect_equal(AMSE(y, f), 0.5 / (5 / 3))
})

test_that("simulated data are coherent", {
  sim <- sim_hier_data(Tn = 60, nb = 2, cps_bottom = list(20, 40))
  expect_identical(dim(sim$Y), c(60L, 3L))
  expect_equal(unname(sim$Y), unname(sim$Y[, 1:2] %*% t(sim$S)))
})

test_that("plots build", {
  hier <- new_hierarchy(rbind(diag(2), 1), c(1, 1, 0))
  expect_no_error(ggplot2::ggplot_build(plot_hierarchy(hier)))
  expect_no_error(ggplot2::ggplot_build(plot_series_cps(rnorm(10), 5)))
})

test_that("argument checks give clear errors", {
  hier <- new_hierarchy(rbind(diag(2), 1), c(1, 1, 0))
  expect_error(detect_cp_window("a"), "numeric")
  expect_error(detect_cp_window(1:10, max_cp = -1), "max_cp")
  expect_error(detect_cp_window(1:10, min_seg_len = 1.5), "min_seg_len")
  expect_error(detect_cp_window(1:10, cost_fun = "mean"), "function")
  expect_error(detect_cp_window(1:10, cost_fun = function(x, a, b) NA), "missing value")
  expect_error(detect_cp_independent(1:10), "matrix")
  expect_error(detect_cp_independent(cbind(c(1, NA, 2))), "missing")
  expect_identical(detect_cp_independent(data.frame(a = rep(1, 9))), list(integer(0)))
  expect_error(structured_fit(hierarchy = hier, h = 1, yhatB = matrix(1, 2, 2)), "yhatB")
  expect_error(structured_fit(hierarchy = hier, h = 1, yhatB = rbind(1:2), lambda = -1,
                              tune = FALSE), "lambda")
  Y <- cbind(1:30, 30:1, 31)
  expect_identical(dim(structured_fit(Y, hier, h = 2)$yhatB), c(2L, 2L))
  expect_identical(colnames(ensure_colnames(matrix(1:2, 1), c("a", "b"))), c("a", "b"))
})
