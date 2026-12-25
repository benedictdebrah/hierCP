test_that("each guided segmentation is optimal: exhaustive search", {
  hier <- new_hierarchy(matrix(c(1, 1), 2, 1), c(1, 0)) # one child, one parent
  for (i in 1:40) {
    set.seed(i)
    x <- rnorm(10) + rep(rnorm(2, 0, 3), each = 5)
    y <- rnorm(10) + rep(rnorm(2, 0, 3), each = 5)
    Y <- cbind(x, y)
    eta <- runif(1, 0, 2)
    cap <- sample(1:4, 1)
    inh <- sample(c("none", "soft", "strict"), 1)
    reach <- c(none = Inf, soft = 1, strict = 0)[[inh]]
    betas <- c(1, 1)
    for (dir in c("topdown", "bottomup")) {
      f <- if (dir == "topdown") {
        function(...) detect_cp_topdown(..., soft_inherit_window = 1)
      } else {
        function(...) detect_cp_bottomup(..., soft_aggregate_window = 1)
      }
      taus <- f(Y, hier, eta = eta, inheritance = inh, align_cap = cap, betas = betas)
      first <- if (dir == "topdown") 2 else 1
      second <- 3 - first
      expect_equal(objective(Y[, first], taus[[first]], 1), brute_force(Y[, first], 1)$value)
      guide <- taus[[first]]
      v <- noise_variance(Y[, second])
      pen <- function(t) {
        d <- if (length(guide)) min(abs(t - guide)) else Inf
        if (inh != "none" && d > reach) Inf else eta * v * min(cap, d)
      }
      expect_equal(objective(Y[, second], taus[[second]], 1, pen = pen),
                   brute_force(Y[, second], 1, pen = pen)$value)
    }
  }
})

test_that("aligned changepoints cost nothing extra", {
  p <- alignment_penalty(c(40, 100, 160), weight = 2, cap = 5)
  expect_equal(vapply(c(40, 100, 103, 130), p, 1), c(0, 0, 6, 10))
  expect_equal(alignment_penalty(NULL, 2, 5)(7), 10)
  expect_equal(alignment_penalty(NULL, 2, 5, reach = 3)(7), Inf)
})

test_that("eta = 0 without inheritance is independent detection", {
  sim <- sim_hier_data(seed = 4)
  hier <- new_hierarchy(sim$S, sim$levels)
  ind <- detect_cp_independent(sim$Y)
  expect_identical(detect_cp_topdown(sim$Y, hier, eta = 0), ind)
  expect_identical(detect_cp_bottomup(sim$Y, hier, eta = 0), ind)
})

test_that("changes that cancel in the total are kept unless inheritance forbids them", {
  sim <- sim_hier_data(Tn = 100, nb = 2, cps_bottom = list(50, 50), jumps = list(6, -6), seed = 1)
  hier <- new_hierarchy(sim$S, sim$levels)
  expect_identical(detect_cp_topdown(sim$Y, hier), list(50L, 50L, integer(0)))
  for (inh in c("soft", "strict")) {
    expect_identical(detect_cp_topdown(sim$Y, hier, inheritance = inh),
                     rep(list(integer(0)), 3))
  }
})

test_that("options are checked", {
  sim <- sim_hier_data(seed = 1)
  hier <- new_hierarchy(sim$S, sim$levels)
  expect_error(detect_cp_topdown(sim$Y, hier, eta = -1), "eta")
  expect_error(detect_cp_bottomup(sim$Y, hier, inheritance = "x"), "should be one of")
  expect_error(detect_cp_topdown(sim$Y, hier, betas = 1), "one value per series")
})

test_that("unbalanced hierarchy of the original proposal is handled", {
  # Bottoms AA, AB, BB, BAA, BAB, BAC; then BA, A, B, Y.
  S <- rbind(diag(6), c(0, 0, 0, 1, 1, 1), c(1, 1, 0, 0, 0, 0), c(0, 0, 1, 1, 1, 1), 1)
  hier <- new_hierarchy(S, c(2, 2, 2, 3, 3, 3, 2, 1, 1, 0))
  map <- get_parent_child_map(hier)
  expect_identical(unlist(map$parents), c(8L, 8L, 9L, 7L, 7L, 7L, 9L, 10L, 10L))
  expect_identical(map$parents[[10]], integer(0))
  expect_identical(map$children[c(7:10, 1)], list(4:6, 1:2, c(3L, 7L), 8:9, integer(0)))
  # A bottom series directly under the top, two levels away.
  hier <- new_hierarchy(rbind(diag(3), c(1, 1, 0), 1), c(2, 2, 2, 1, 0))
  expect_identical(get_parent_child_map(hier)$parents[[3]], 5L)
})

test_that("grouped structures give several parents", {
  # Region (1, 2) by product (x, y).
  S <- rbind(diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1), c(1, 0, 1, 0), c(0, 1, 0, 1), 1)
  map <- get_parent_child_map(new_hierarchy(S, c(2, 2, 2, 2, 1, 1, 1, 1, 0)))
  expect_identical(map$parents[[1]], c(5L, 7L))
  expect_identical(map$parents[[4]], c(6L, 8L))
  expect_identical(map$children[[9]], 5:8)
})

test_that("invalid hierarchies are rejected", {
  S <- rbind(diag(2), 1)
  expect_error(new_hierarchy(S[3:1, ], c(0, 1, 1)), "identity")
  expect_error(new_hierarchy(S, c(0, 0, 1)), "lower level")
  expect_error(new_hierarchy(S, c(1, 1, 0.5)), "integers")
  expect_error(new_hierarchy(S, c(1, 1, 0), c("a", "a", "b")), "distinct")
  expect_error(new_hierarchy(rbind(S, 0), c(1, 1, 0, 0)), "include a series")
  expect_error(new_hierarchy(-S, c(1, 1, 0)), "non-negative")
})
