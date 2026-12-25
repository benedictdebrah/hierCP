#' Coupled changepoint detection
#'
#' Segments all series of a hierarchy together by minimising one objective that
#' favours changepoints shared by parents and children. Unlike
#' [detect_cp_topdown()] and [detect_cp_bottomup()], no level is fixed first.
#'
#' With `v_j` the [noise_variance()] of series `j` (1 for the Gaussian cost) and
#' `d(t, A)` the distance from `t` to the nearest element of `A` (infinite if `A`
#' is empty), the objective is the sum of
#'
#' * `(segment costs + betas[j] * number of changepoints) / v_j` over series;
#' * `eta * min(align_cap, d(t, changepoints of the parent))` over every
#'   changepoint `t` of every child, for each of its parents;
#' * `eta_parent * min(align_cap, d(t, changepoints of all its children))` over
#'   every changepoint `t` of every parent.
#'
#' The algorithm updates one series at a time, each time finding the exact
#' optimum given all others, until no update lowers the objective. It starts from
#' the independent, top-down and bottom-up solutions and returns the best result.
#' This need not be the global minimum.
#'
#' In simulations with equal false-positive rates it found more weak changes
#' shared by all series than independent detection and fewer changes in single
#' series, but it was no better overall than [detect_cp_topdown()], and slower. It
#' is stricter than independent detection at the same `betas`: a multiplier of
#' about 1.75 in [cp_penalty()] gave equal rates in that study. See
#' `SIMULATION_RESULTS.md` in the package repository.
#'
#' With `eta = eta_parent = 0` the result equals [detect_cp_independent()].
#'
#' @inheritParams detect_hierarchical
#' @param eta Non-negative weight for child changepoints without a parent
#'   changepoint nearby.
#' @param eta_parent Non-negative weight for parent changepoints that no child
#'   explains.
#' @param max_iter Maximum number of passes over the series for each start.
#' @return List with one integer vector of changepoints per series, with the
#'   value of the objective in attribute `"objective"`.
#' @examples
#' sim <- sim_hier_data(Tn = 80, seed = 1)
#' hier <- new_hierarchy(sim$S, sim$levels)
#' detect_cp_coupled(sim$Y, hier)
#' @export
detect_cp_coupled <- function(Y, hierarchy, eta = 1, eta_parent = eta,
                              cost = c("mean", "gaussian", "trend"), min_seg_len = NULL,
                              align_cap = 5, betas = NULL, max_iter = 50) {
  cost <- match.arg(cost)
  Y <- check_Y(Y, hierarchy$nt)
  check_non_negative(eta, "eta")
  check_non_negative(eta_parent, "eta_parent")
  check_non_negative(align_cap, "align_cap")
  max_iter <- check_horizon(max_iter)
  betas <- series_penalties(Y, betas, cost)
  independent <- detect_cp_independent(Y, betas = betas, cost = cost,
                                       min_seg_len = min_seg_len)
  model <- coupled_model(Y, hierarchy, eta, eta_parent, cost, min_seg_len,
                         align_cap, betas)
  sequential <- lapply(c("topdown", "bottomup"), function(d) {
    detect_sequential(Y, hierarchy, eta, 0, cost, min_seg_len, "none",
                      align_cap, betas, direction = d)
  })
  starts <- unique(c(list(independent), sequential))
  fits <- lapply(starts, coupled_descent, model = model, max_iter = max_iter)
  value <- vapply(fits, `[[`, numeric(1), "value")
  best <- fits[[which.min(value)]]
  structure(best$taus, objective = best$value)
}

coupled_model <- function(Y, hierarchy, eta, eta_parent, cost, min_seg_len,
                          align_cap, betas) {
  p <- ncol(Y)
  if (is.null(min_seg_len)) min_seg_len <- default_min_seg_len(cost)
  scale <- if (cost != "gaussian") apply(Y, 2, noise_variance) else rep(1, p)
  map <- get_parent_child_map(hierarchy)
  list(
    n = nrow(Y), p = p, eta = eta, eta_parent = eta_parent, cap = align_cap,
    min_seg_len = as.integer(min_seg_len), beta = betas / scale,
    parents = map$parents, children = map$children,
    order = order(hierarchy$levels),
    cost = lapply(seq_len(p), function(j) {
      f <- make_cost(Y[, j], cost_function(cost))$eval
      v <- scale[j]
      function(s, t) f(s, t) / v
    })
  )
}

# min(cap, distance from each t to the nearest element of `guide`)
capped_distance <- function(t, guide, cap) {
  if (!length(guide)) return(rep(cap, length(t)))
  d <- rep(Inf, length(t))
  for (g in guide) d <- pmin(d, abs(t - g))
  pmin(cap, d)
}

coupled_objective <- function(taus, model) {
  total <- 0
  for (j in seq_len(model$p)) {
    tau <- taus[[j]]
    ends <- c(0, tau, model$n)
    k <- length(tau)
    total <- total + model$beta[j] * k + sum(vapply(seq_len(k + 1L), function(i) {
      model$cost[[j]](ends[i], ends[i + 1L])
    }, numeric(1)))
    for (q in model$parents[[j]]) {
      total <- total + model$eta * sum(capped_distance(tau, taus[[q]], model$cap))
    }
    if (length(model$children[[j]])) {
      total <- total + model$eta_parent *
        sum(capped_distance(tau, unlist(taus[model$children[[j]]]), model$cap))
    }
  }
  total
}

# Exact optimum for series j given the others. Terms in which j's changepoints
# are penalised depend on their positions; terms in which j explains changepoints
# of its relatives (`guide`) add up over the segments of j.
coupled_update <- function(j, taus, model) {
  n <- model$n
  if (n < 2L * model$min_seg_len) return(integer(0))
  at <- seq_len(n - 1L)
  pen <- numeric(n - 1L)
  guide <- cap <- weight <- numeric(0)
  for (q in model$parents[[j]]) {
    pen <- pen + model$eta * capped_distance(at, taus[[q]], model$cap)
    siblings <- setdiff(model$children[[q]], j)
    guide <- c(guide, taus[[q]])
    cap <- c(cap, capped_distance(taus[[q]], unlist(taus[siblings]), model$cap))
    weight <- c(weight, rep(model$eta_parent, length(taus[[q]])))
  }
  if (length(model$children[[j]])) {
    below <- unlist(taus[model$children[[j]]])
    pen <- pen + model$eta_parent * capped_distance(at, below, model$cap)
    guide <- c(guide, below)
    cap <- c(cap, rep(model$cap, length(below)))
    weight <- c(weight, rep(model$eta, length(below)))
  }
  keep <- weight * cap > 0
  guide <- guide[keep]
  cap <- cap[keep]
  weight <- weight[keep]

  base <- model$cost[[j]]
  cost <- if (!length(guide)) base else function(s, t) {
    out <- base(s, t)
    left <- replace(s, s == 0L, -Inf) # the ends of the series explain nothing
    for (k in which(guide <= t)) {
      right <- if (t == n) Inf else t - guide[k]
      out <- out + (s < guide[k]) * weight[k] * pmin(cap[k], right, guide[k] - left)
    }
    out
  }
  pelt(n, cost, model$beta[j], c(0, pen, 0), model$min_seg_len, prune = TRUE)
}

coupled_descent <- function(taus, model, max_iter) {
  value <- coupled_objective(taus, model)
  # A series needs a new update only after one of the series it interacts with
  # (parents, children, siblings) has changed.
  linked <- lapply(seq_len(model$p), function(j) {
    unique(unlist(c(model$parents[j], model$children[c(j, model$parents[[j]])])))
  })
  stale <- rep(TRUE, model$p)
  for (iter in seq_len(max_iter)) {
    for (j in model$order[stale[model$order]]) {
      stale[j] <- FALSE
      new <- taus
      new[[j]] <- coupled_update(j, taus, model)
      if (identical(new[[j]], taus[[j]])) next
      v <- coupled_objective(new, model)
      # Require a real decrease, so that ties cannot cause cycling.
      if (v < value - 1e-9 * (1 + abs(value))) {
        taus <- new
        value <- v
        stale[setdiff(linked[[j]], j)] <- TRUE
      }
    }
    if (!any(stale)) return(list(taus = taus, value = value))
  }
  warning("Coupled detection did not converge; increase `max_iter`.", call. = FALSE)
  list(taus = taus, value = value)
}
