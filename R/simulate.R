#' Simulate a hierarchy with mean changes
#'
#' Bottom series are piecewise constant means plus Gaussian noise. Upper series
#' are their sums.
#'
#' @param Tn Length of the series.
#' @param nb Number of bottom series.
#' @param cps_bottom List with the changepoints of each bottom series (last index
#'   before each change). By default, one or two per series.
#' @param noise Noise standard deviation, one value or one per bottom series.
#' @param jumps Change in mean at each changepoint: a list matching
#'   `cps_bottom`, or one number used throughout. By default 3 noise standard
#'   deviations (3 if there is no noise) with random signs.
#' @param S,levels Summing matrix and levels; see [new_hierarchy()]. By default
#'   the bottom series and their total.
#' @param rho Correlation between the noise of any two bottom series, from 0 to
#'   less than 1.
#' @param phi First-order autocorrelation of the noise.
#' @param seed Optional seed. If given, the state of the random number generator
#'   is restored afterwards.
#' @return List with the data `Y`, `S` and `levels`; the true `means` (same
#'   dimensions as `Y`); and the true changepoints `cps` of every series.
#'   Changes that cancel in an upper series are not among its changepoints.
#' @examples
#' sim <- sim_hier_data(Tn = 100, nb = 2, cps_bottom = list(50, 50),
#'                      jumps = list(4, -4), seed = 1)
#' sim$cps # the changes cancel in the total
#' @export
sim_hier_data <- function(Tn = 120, nb = 3, cps_bottom = NULL, noise = 1,
                          jumps = NULL, S = NULL, levels = NULL, rho = 0,
                          phi = 0, seed = NULL) {
  if (!is.null(seed)) {
    old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit({
      if (is.null(old)) {
        rm(".Random.seed", envir = globalenv())
      } else {
        assign(".Random.seed", old, envir = globalenv())
      }
    })
    set.seed(seed)
  }
  if (is.null(S)) {
    S <- rbind(diag(nb), 1)
    dimnames(S) <- list(c(paste0("B", seq_len(nb)), "Total"), NULL)
    levels <- c(rep(1L, nb), 0L)
  } else if (missing(nb)) {
    nb <- ncol(S)
  }
  hier <- new_hierarchy(S, levels, rownames(S))
  if (hier$nb != nb) stop("`S` must have `nb` columns.", call. = FALSE)
  if (is.null(cps_bottom)) {
    cps_bottom <- rep_len(lapply(list(c(1 / 3, 3 / 4), 1 / 2, 7 / 12),
                                 function(f) unique(round(f * Tn))), nb)
  }
  if (!is.list(cps_bottom) || length(cps_bottom) != nb) {
    stop("`cps_bottom` must be a list with one element per bottom series.", call. = FALSE)
  }
  if (!is.numeric(noise) || !length(noise) %in% c(1L, nb) || any(noise < 0)) {
    stop("`noise` must be one non-negative value, or one per bottom series.", call. = FALSE)
  }
  if (rho < 0 || rho >= 1) stop("`rho` must be in [0, 1).", call. = FALSE)
  if (abs(phi) >= 1) stop("`phi` must be between -1 and 1.", call. = FALSE)
  noise <- rep_len(noise, nb)

  means <- matrix(0, Tn, nb)
  for (i in seq_len(nb)) {
    cps <- cps_bottom[[i]]
    if (!length(cps)) next
    if (any(cps %% 1 != 0) || any(cps < 1) || any(cps >= Tn) || is.unsorted(cps, strictly = TRUE)) {
      stop("Changepoints must be increasing integers from 1 to Tn - 1.", call. = FALSE)
    }
    jump <- if (is.null(jumps)) {
      sample(c(-1, 1), length(cps), replace = TRUE) * 3 * if (noise[i] > 0) noise[i] else 1
    } else if (is.list(jumps)) {
      if (length(jumps) != nb) stop("`jumps` must match `cps_bottom`.", call. = FALSE)
      jumps[[i]]
    } else {
      rep_len(jumps, length(cps))
    }
    if (length(jump) != length(cps)) stop("`jumps` must match `cps_bottom`.", call. = FALSE)
    means[, i] <- c(0, cumsum(jump))[findInterval(seq_len(Tn) - 1, cps) + 1]
  }

  # Standard normal innovations, correlated across series, then AR(1) in time
  # with unit marginal variance.
  z <- sqrt(rho) * stats::rnorm(Tn) + sqrt(1 - rho) * matrix(stats::rnorm(Tn * nb), Tn)
  if (phi != 0) {
    for (t in seq_len(Tn)[-1]) z[t, ] <- phi * z[t - 1, ] + sqrt(1 - phi^2) * z[t, ]
  }
  Y <- (means + z * rep(noise, each = Tn)) %*% t(S)
  means <- means %*% t(S)
  colnames(Y) <- colnames(means) <- hier$names
  scale <- max(1, abs(means))
  cps <- lapply(seq_len(hier$nt), function(j) which(abs(diff(means[, j])) > 1e-10 * scale))
  names(cps) <- hier$names
  list(Y = Y, S = S, levels = hier$levels, means = means, cps = cps)
}
