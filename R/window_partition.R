#' Changepoint detection by exact penalised optimal partitioning
#'
#' Minimises the sum of segment costs plus `beta` per changepoint, using dynamic
#' programming with the pruning rule of Killick, Fearnhead and Eckley (2012).
#'
#' With `F(0) = -beta`, the recursion is
#' `F(t) = min_s F(s) + C(s + 1, t) + beta + p(s)`, where `p` is `extra_penalty`.
#' For the built-in costs, splitting a segment never increases its cost, so a
#' candidate `s` can be dropped once
#' `F(s) + C(s + 1, t) + p(s) > F(t) + p(t)`. When a minimum segment length is
#' imposed, the drop is delayed until a segment starting after `t` is feasible.
#' User-supplied costs are not pruned, because that property is unknown.
#'
#' The mean cost is the raw residual sum of squares, so `beta` must be on the
#' scale of the noise variance; the default from [cp_penalty()] estimates it.
#' Independent noise is assumed: autocorrelation causes false changepoints.
#'
#' @param x Numeric vector without missing values.
#' @param w Deprecated and ignored. It formerly limited the number of candidate
#'   starts, which forced false changepoints about every `w` observations.
#' @param beta Non-negative penalty per changepoint. Default [cp_penalty()],
#'   using the version for the chosen cost. Required for a
#'   user-supplied cost.
#' @param cost_fun [segment_cost_mean], [segment_cost_gaussian],
#'   [segment_cost_trend], or a function `f(x, a, b)` returning the cost of
#'   `x[a:b]`.
#' @param max_cp Maximum number of changepoints. If the unconstrained solution
#'   has more, the best solution with at most `max_cp` is found exactly.
#' @param extra_penalty Optional function of a changepoint location returning an
#'   additional non-negative penalty (`Inf` forbids that location).
#' @param min_seg_len Minimum segment length. Default 1, or 5 for
#'   [segment_cost_gaussian] and [segment_cost_trend]. It must be at least 2 for
#'   the Gaussian cost.
#' @return Integer vector of changepoints in increasing order. Each is the last
#'   index of a segment; the end of the series is not included.
#' @references Killick, R., Fearnhead, P. and Eckley, I. A. (2012). Optimal
#'   detection of changepoints with a linear computational cost. *Journal of the
#'   American Statistical Association*, 107(500), 1590-1598.
#'   \doi{10.1080/01621459.2012.737745}
#' @examples
#' set.seed(1)
#' x <- c(rnorm(50), rnorm(50, mean = 4))
#' detect_cp_window(x)
#' @export
detect_cp_window <- function(x, w = NULL, beta = NULL,
                             cost_fun = segment_cost_mean, max_cp = Inf,
                             extra_penalty = NULL, min_seg_len = NULL) {
  warn_window(w)
  x <- check_series(x)
  n <- length(x)
  cost_type <- cost_name(cost_fun)
  if (is.null(beta)) {
    if (is.null(cost_type)) {
      stop("`beta` is required with a user-supplied cost.", call. = FALSE)
    }
    beta <- cp_penalty(x, cost_type)
  }
  if (!is.numeric(beta) || length(beta) != 1L || !is.finite(beta) || beta < 0) {
    stop("`beta` must be a single non-negative number.", call. = FALSE)
  }
  if (!is.numeric(max_cp) || length(max_cp) != 1L || is.na(max_cp) || max_cp < 0) {
    stop("`max_cp` must be a single non-negative number.", call. = FALSE)
  }

  if (is.null(min_seg_len)) {
    min_seg_len <- if (is.null(cost_type)) 1L else default_min_seg_len(cost_type)
  }
  if (!is.numeric(min_seg_len) || length(min_seg_len) != 1L ||
      !is.finite(min_seg_len) || min_seg_len < 1 || min_seg_len %% 1 != 0) {
    stop("`min_seg_len` must be a single positive integer.", call. = FALSE)
  }
  if (identical(cost_type, "gaussian") && min_seg_len < 2) {
    stop("`min_seg_len` must be at least 2 for the Gaussian cost.", call. = FALSE)
  }
  if (n < 2 * min_seg_len || max_cp < 1) return(integer(0))

  pen <- position_penalty(extra_penalty, n)
  cost <- make_cost(x, cost_fun)
  tau <- pelt(n, cost$eval, beta, pen, as.integer(min_seg_len), cost$prune)
  if (length(tau) > max_cp) {
    tau <- segment_neighbourhood(n, cost$eval, beta, pen,
                                 as.integer(min_seg_len), as.integer(max_cp))
  }
  tau
}

# In the functions below, state t = 0..n is stored at index t + 1, and
# cost(s, t) is the cost of x[(s + 1):t], vectorised over s.

pelt <- function(n, cost, beta, pen, min_seg_len, prune) {
  Fval <- c(-beta, rep(Inf, n))
  back <- integer(n)
  cand <- 0L
  expiry <- Inf # time from which each candidate can no longer be optimal
  for (t in seq.int(min_seg_len, n)) {
    new <- t - min_seg_len
    if (new >= min_seg_len) {
      cand <- c(cand, new)
      expiry <- c(expiry, Inf)
    }
    keep <- expiry > t
    cand <- cand[keep]
    expiry <- expiry[keep]

    base <- Fval[cand + 1L] + cost(cand, t) + pen[cand + 1L]
    i <- which.min(base)
    Fval[t + 1L] <- base[i] + beta
    back[t] <- cand[i]

    if (prune && t < n) {
      bound <- Fval[t + 1L] + pen[t + 1L]
      # The tolerance only ever keeps extra candidates.
      drop <- base > bound + 1e-8 * (1 + abs(bound))
      expiry[drop] <- pmin(expiry[drop], t + min_seg_len)
    }
  }
  backtrack(back, n)
}

backtrack <- function(back, n) {
  tau <- integer(0)
  t <- n
  while ((s <- back[t]) > 0L) {
    tau <- c(s, tau)
    t <- s
  }
  tau
}

# Exact minimiser with at most `max_cp` changepoints.
segment_neighbourhood <- function(n, cost, beta, pen, min_seg_len, max_cp) {
  G <- matrix(Inf, max_cp + 1L, n + 1L) # row k + 1: exactly k changepoints
  back <- matrix(0L, max_cp + 1L, n)
  for (t in seq.int(min_seg_len, n)) {
    G[1L, t + 1L] <- cost(0L, t)
    if (t < 2L * min_seg_len) next
    s <- seq.int(min_seg_len, t - min_seg_len)
    step <- cost(s, t) + pen[s + 1L] + beta
    for (k in seq_len(max_cp)) {
      v <- G[k, s + 1L] + step
      i <- which.min(v)
      G[k + 1L, t + 1L] <- v[i]
      back[k + 1L, t] <- s[i]
    }
  }
  k <- which.min(G[, n + 1L]) - 1L
  tau <- integer(k)
  t <- n
  while (k > 0L) {
    t <- back[k + 1L, t]
    tau[k] <- t
    k <- k - 1L
  }
  tau
}

# Vectorised segment cost, and whether pruning with K = 0 is valid for it.
make_cost <- function(x, cost_fun) {
  if (identical(cost_fun, segment_cost_mean) ||
      identical(cost_fun, segment_cost_gaussian)) {
    x <- x - mean(x) # avoids cancellation when the level is large
    cx <- c(0, cumsum(x))
    cx2 <- c(0, cumsum(x^2))
    sse <- function(s, t) {
      pmax(0, cx2[t + 1L] - cx2[s + 1L] - (cx[t + 1L] - cx[s + 1L])^2 / (t - s))
    }
    if (identical(cost_fun, segment_cost_mean)) {
      return(list(eval = sse, prune = TRUE))
    }
    # Adding (not truncating at) the floor keeps the cost valid for pruning.
    # Making it relative keeps the result independent of units.
    v <- mean(x^2)
    floor_v <- if (v > 0) 1e-8 * v else 1
    return(list(
      eval = function(s, t) (t - s) * log(sse(s, t) / (t - s) + floor_v),
      prune = TRUE
    ))
  }
  if (identical(cost_fun, segment_cost_trend)) {
    # The cost is unchanged by removing one line from the whole series, which
    # avoids cancellation when the level or slope is large.
    n <- length(x)
    u <- seq_len(n) - (n + 1) / 2
    x <- x - mean(x)
    if (n > 1) x <- x - u * sum(u * x) / sum(u^2)
    cu <- c(0, cumsum(u))
    cuu <- c(0, cumsum(u^2))
    cx <- c(0, cumsum(x))
    cxx <- c(0, cumsum(x^2))
    cux <- c(0, cumsum(u * x))
    return(list(eval = function(s, t) {
      m <- t - s
      su <- cu[t + 1L] - cu[s + 1L]
      sx <- cx[t + 1L] - cx[s + 1L]
      suu <- cuu[t + 1L] - cuu[s + 1L] - su^2 / m
      sux <- cux[t + 1L] - cux[s + 1L] - su * sx / m
      sxx <- cxx[t + 1L] - cxx[s + 1L] - sx^2 / m
      pmax(0, sxx - ifelse(m > 1, sux^2 / suu, 0))
    }, prune = TRUE))
  }
  if (!is.function(cost_fun)) stop("`cost_fun` must be a function.", call. = FALSE)
  list(
    eval = function(s, t) {
      v <- vapply(s, function(si) as.numeric(cost_fun(x, si + 1L, t)), numeric(1))
      if (anyNA(v)) {
        stop("`cost_fun` returned a missing value; consider a larger `min_seg_len`.",
             call. = FALSE)
      }
      v
    },
    prune = FALSE
  )
}

position_penalty <- function(extra_penalty, n) {
  if (is.null(extra_penalty)) return(numeric(n + 1L))
  p <- vapply(seq_len(n - 1L), function(t) as.numeric(extra_penalty(t)), numeric(1))
  if (anyNA(p) || any(p < 0)) {
    stop("`extra_penalty` must return non-negative, non-missing values.", call. = FALSE)
  }
  c(0, p, 0) # neither end of the series is a changepoint
}
