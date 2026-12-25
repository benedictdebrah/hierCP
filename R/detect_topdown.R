#' Top-down and bottom-up changepoint detection
#'
#' Heuristics that pass changepoints from one level of the hierarchy to the
#' next. Each series is segmented by [detect_cp_window()] with penalty
#' `log(n) / (1 + level)`. Changepoints further than the soft window from every
#' changepoint of the related series are then dropped, unless that would drop
#' all of them.
#'
#' These procedures are **experimental and under revision**. The penalty does not
#' account for noise variance and gives many false positives; the final filter
#' can remove genuine changes; and with `eta > 0` the penalty is the summed
#' distance to *all* related changepoints, so it also penalises aligned ones.
#' Prefer [detect_cp_independent()] with a suitable penalty.
#'
#' @param Y Numeric matrix, columns ordered as the rows of the summing matrix.
#' @param hierarchy Object from [new_hierarchy()].
#' @param eta Weight of the misalignment penalty (0 for none).
#' @param w Deprecated and ignored.
#' @param soft_inherit_window,soft_aggregate_window Largest distance to a
#'   parent's (top-down) or child's (bottom-up) changepoint; 0 disables the
#'   filter.
#' @param cost `"mean"` or `"gaussian"` (mean and variance).
#' @param min_seg_len Minimum segment length; see [detect_cp_window()].
#' @return List with one integer vector of changepoints per series.
#' @examples
#' sim <- sim_hier_data(Tn = 80)
#' hier <- new_hierarchy(sim$S, sim$levels)
#' detect_cp_topdown(sim$Y, hier)
#' detect_cp_bottomup(sim$Y, hier)
#' @name detect_hierarchical
NULL

#' @rdname detect_hierarchical
#' @export
detect_cp_topdown <- function(Y, hierarchy, eta = 0, w = NULL,
                              soft_inherit_window = 5,
                              cost = c("mean", "gaussian"), min_seg_len = NULL) {
  warn_window(w)
  detect_sequential(Y, hierarchy, eta, soft_inherit_window, match.arg(cost),
                    min_seg_len, order = "topdown")
}

# Visits levels in order; each series is guided by already visited relatives.
detect_sequential <- function(Y, hierarchy, eta, window, cost, min_seg_len, order) {
  Y <- check_Y(Y, hierarchy$nt)
  levels <- hierarchy$levels
  n <- nrow(Y)
  map <- get_parent_child_map(hierarchy)
  relatives <- if (order == "topdown") map$parents else map$children
  taus <- rep(list(integer(0)), ncol(Y))

  for (j in base::order(levels, decreasing = order == "bottomup")) {
    guide <- unlist(taus[relatives[[j]]])
    penalty <- if (eta > 0 && length(guide)) {
      function(t) eta * misalignment_R(t, guide)
    }
    tau <- detect_cp_window(Y[, j], beta = log(n) / (1 + levels[j]),
                            cost_fun = cost_function(cost),
                            extra_penalty = penalty, min_seg_len = min_seg_len)
    if (window > 0 && length(guide)) {
      keep <- vapply(tau, function(t) any(abs(guide - t) <= window), logical(1))
      if (any(keep)) tau <- tau[keep]
    }
    taus[[j]] <- tau
  }
  taus
}
