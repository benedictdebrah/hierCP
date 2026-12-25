#' Top-down and bottom-up changepoint detection
#'
#' Segments one series at a time, using the changepoints already found in
#' related series as a guide: those of the parents for `detect_cp_topdown()`,
#' and those of the children for `detect_cp_bottomup()`. Series without
#' relatives are segmented without a guide.
#'
#' A changepoint at `t` costs `beta + eta * v * min(align_cap, d(t))`, where
#' `d(t)` is the distance to the nearest guide changepoint (infinite if there is
#' none) and `v` is [noise_variance()], or 1 for the Gaussian cost. Aligned changepoints incur no extra cost, and the extra cost never
#' exceeds `eta * v * align_cap`, so strong unaligned changes are still found.
#' This matters because opposite changes in two children can cancel in their
#' parent.
#'
#' `inheritance` can also restrict where changepoints are allowed: `"soft"`
#' allows only locations within the soft window of a guide changepoint, and
#' `"strict"` only the guide changepoints themselves. If the relatives have no
#' changepoints, none are then allowed. Given the guide, each series is
#' segmented optimally, but errors in the guide are passed on and are not
#' revised.
#'
#' In simulations with equal false-positive rates, top-down detection found more
#' weak changes shared by all series than [detect_cp_independent()], and fewer
#' changes in single series. Bottom-up detection differed little from independent
#' detection. `"strict"` inheritance missed all changes that cancel in the total.
#' The alignment penalty makes these strategies stricter than independent
#' detection at the same `betas`; in that study the default multiplier of 2.5
#' would have had to be about 2.1 (top-down) or 2.4 (bottom-up) for equal
#' false-positive rates. See `SIMULATION_RESULTS.md` in the package repository.
#'
#' @param Y Numeric matrix, columns ordered as the rows of the summing matrix.
#' @param hierarchy Object from [new_hierarchy()].
#' @param eta Non-negative weight of the misalignment penalty.
#' @param w Deprecated and ignored.
#' @param soft_inherit_window,soft_aggregate_window Largest distance to a guide
#'   changepoint when `inheritance = "soft"`.
#' @param cost `"mean"`, `"gaussian"` (mean and variance) or `"trend"` (level and
#'   slope); see [segment_cost_mean()].
#' @param min_seg_len Minimum segment length; see [detect_cp_window()].
#' @param inheritance `"none"`, `"soft"` or `"strict"`.
#' @param align_cap Distance beyond which misalignment costs no more.
#' @param betas Penalty per changepoint: one value per series, or a function; see
#'   [detect_cp_independent()].
#' @return List with one integer vector of changepoints per series.
#' @examples
#' sim <- sim_hier_data(Tn = 80, seed = 1)
#' hier <- new_hierarchy(sim$S, sim$levels)
#' detect_cp_topdown(sim$Y, hier)
#' detect_cp_bottomup(sim$Y, hier, inheritance = "soft")
#' @name detect_hierarchical
NULL

#' @rdname detect_hierarchical
#' @export
detect_cp_topdown <- function(Y, hierarchy, eta = 1, w = NULL,
                              soft_inherit_window = 5,
                              cost = c("mean", "gaussian", "trend"), min_seg_len = NULL,
                              inheritance = c("none", "soft", "strict"),
                              align_cap = 5, betas = NULL) {
  warn_window(w)
  detect_sequential(Y, hierarchy, eta, soft_inherit_window, match.arg(cost),
                    min_seg_len, match.arg(inheritance), align_cap, betas,
                    direction = "topdown")
}

# Visits levels in order; each series is guided by already visited relatives.
detect_sequential <- function(Y, hierarchy, eta, window, cost, min_seg_len,
                              inheritance, align_cap, betas, direction) {
  Y <- check_Y(Y, hierarchy$nt)
  check_non_negative(eta, "eta")
  check_non_negative(window, "soft window")
  check_non_negative(align_cap, "align_cap")
  betas <- series_penalties(Y, betas, cost)
  map <- get_parent_child_map(hierarchy)
  relatives <- if (direction == "topdown") map$parents else map$children
  reach <- switch(inheritance, none = Inf, soft = window, strict = 0)
  taus <- rep(list(integer(0)), ncol(Y))

  for (j in order(hierarchy$levels, decreasing = direction == "bottomup")) {
    penalty <- NULL
    if (length(relatives[[j]])) {
      guide <- unlist(taus[relatives[[j]]])
      unit <- if (cost == "gaussian") 1 else noise_variance(Y[, j])
      penalty <- alignment_penalty(guide, eta * unit, align_cap, reach)
    }
    taus[[j]] <- detect_cp_window(Y[, j], beta = betas[j],
                                  cost_fun = cost_function(cost),
                                  extra_penalty = penalty,
                                  min_seg_len = min_seg_len)
  }
  taus
}

alignment_penalty <- function(guide, weight, cap, reach = Inf) {
  force(guide); force(weight); force(cap); force(reach)
  function(t) {
    d <- if (length(guide)) min(abs(guide - t)) else Inf
    if (d > reach || (is.finite(reach) && !length(guide))) return(Inf)
    weight * min(cap, d)
  }
}
