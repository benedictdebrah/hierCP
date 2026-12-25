#' Ensure column names of a matrix or data frame
#' @param x Matrix or data frame.
#' @param names Character vector of column names.
#' @return `x` with the given column names.
#' @examples
#' ensure_colnames(matrix(1:4, 2), c("a", "b"))
#' @export
ensure_colnames <- function(x, names) {
  colnames(x) <- names
  x
}

#' Forecast with structured regularization
#'
#' Fits an autoregression with intercept to the last segment of every bottom
#' series, choosing all coefficients jointly to minimise the squared one-step
#' errors of the bottom series plus `lambda` times those of the upper series,
#' and sums the bottom forecasts.
#'
#' With `e_t` the bottom-level errors and `H` the upper rows of the summing
#' matrix, the objective is
#' `sum_i sum_t e_it^2 + sum_t sum_u lambda_u (H e_t)_u^2`.
#' The first term uses the last segment of each series and the second the period
#' common to all last segments. This is generalised least squares, solved
#' exactly. It has **no effect** when all series have the same regressors and
#' segment, for example with `order = 0` and no changepoints.
#'
#' In simulations with first-order autoregressions, regularization did not reduce
#' forecast error once changepoints were detected. See `SIMULATION_RESULTS.md` in
#' the package repository.
#'
#' The approach follows Shiratori, Kobayashi and Takano (2020) and Akuffo (2025);
#' see `citation("hierCP")`.
#'
#' If `lambda` is `NULL`, one value for all upper series is chosen from `grid`
#' by rolling-origin validation on `Y`. Changepoints are detected again in every
#' training period, so no later data are used. The criterion is the squared
#' error of all series, each divided by its noise variance. Values that give an
#' explosive autoregression are not chosen.
#'
#' @param Y Numeric matrix, one column per series, bottom series first.
#' @param hierarchy Object from [new_hierarchy()].
#' @param h Forecast horizon.
#' @param lambda Non-negative weight: one value, one per upper series, or `NULL`
#'   to choose it.
#' @param order Autoregressive order. It is reduced for segments that are short,
#'   constant, or whose own least squares fit is explosive.
#' @param taus List of changepoints, at least for the bottom series. Default
#'   `detect(Y)`.
#' @param detect Function returning such a list for a data matrix. Default
#'   [detect_cp_independent()].
#' @param grid Candidate values of `lambda`.
#' @param n_origins Number of validation periods.
#' @return List with the coherent forecasts `ytilde` (h x series), the forecasts
#'   `yhatB` and `yhatB_star` of the bottom series with `lambda = 0` and with the
#'   chosen `lambda`, `lambda` itself, the `coefficients` (intercept, then lags,
#'   for each bottom series), and `validation`, the criterion for each value of
#'   `grid`, or `NULL`.
#' @references Shiratori, T., Kobayashi, K. and Takano, Y. (2020). Prediction of
#'   hierarchical time series using structured regularization and its application
#'   to artificial neural networks. *PLoS ONE*, 15(11), e0242099.
#'   \doi{10.1371/journal.pone.0242099}
#' @examples
#' sim <- sim_hier_data(Tn = 100, phi = 0.5, seed = 1)
#' hier <- new_hierarchy(sim$S, sim$levels)
#' fit <- structured_fit(sim$Y, hier, h = 3, taus = sim$cps, lambda = 1)
#' fit$ytilde
#' @export
structured_fit <- function(Y, hierarchy, h, lambda = NULL, order = 1, taus = NULL,
                           detect = NULL, grid = c(0, 10^seq(-2, 2, by = 0.5)),
                           n_origins = 5) {
  h <- check_horizon(h)
  Y <- check_Y(Y, hierarchy$nt)
  if (!is.numeric(order) || length(order) != 1L || is.na(order) || order < 0 || order %% 1 != 0) {
    stop("`order` must be a single non-negative integer.", call. = FALSE)
  }
  H <- H_from_S(hierarchy$S)
  if (is.null(detect)) detect <- detect_cp_independent
  if (is.null(taus)) taus <- detect(Y)

  YB <- Y[, seq_len(hierarchy$nb), drop = FALSE]
  validation <- NULL
  if (nrow(H) == 0L) {
    lambda <- numeric(0)
  } else if (is.null(lambda)) {
    validation <- validate_lambda(Y, hierarchy, h, order, detect, grid, n_origins)
    # Best value that is stationary; lambda = 0 always is (see ar_design()).
    for (l in c(validation$lambda[base::order(validation$loss)], 0)) {
      lambda <- l
      if (is_stationary_fit(structured_ar(YB, H, taus, order, rep(l, nrow(H))))) break
    }
  }
  lambda <- check_lambda(lambda, nrow(H))

  fit <- structured_ar(YB, H, taus, order, lambda)
  if (!is_stationary_fit(fit)) {
    warning("This `lambda` gives explosive autoregressions; forecasts may be unusable.",
            call. = FALSE)
  }
  yhatB_star <- forecast_ar(YB, fit, h)
  yhatB <- if (all(lambda == 0)) yhatB_star else {
    forecast_ar(YB, structured_ar(YB, H, taus, order, 0 * lambda), h)
  }
  ytilde <- reconcile(yhatB_star, hierarchy$S)
  colnames(ytilde) <- hierarchy$names
  list(ytilde = ytilde, yhatB = yhatB, yhatB_star = yhatB_star, lambda = lambda,
       coefficients = fit, validation = validation)
}

check_lambda <- function(lambda, n_upper) {
  if (length(lambda) == 1L) lambda <- rep(lambda, n_upper)
  if (!is.numeric(lambda) || length(lambda) != n_upper ||
      any(!is.finite(lambda)) || any(lambda < 0)) {
    stop("`lambda` must have one non-negative value, or one per upper series.",
         call. = FALSE)
  }
  lambda
}

# Joint least squares fit. Returns a list of coefficients c(intercept, lags).
structured_ar <- function(YB, H, taus, order, lambda) {
  n <- nrow(YB)
  nb <- ncol(YB)
  design <- lapply(seq_len(nb), function(i) {
    tau <- taus[[i]]
    ar_design(YB[, i], if (length(tau)) max(tau) else 0L, order)
  })
  size <- vapply(design, function(d) ncol(d$X), integer(1))
  block <- split(seq_len(sum(size)), rep(seq_len(nb), size))
  first <- max(vapply(design, function(d) d$rows[1], numeric(1)))
  shared <- seq.int(first, n)
  Q <- crossprod(H, lambda * H)

  A <- matrix(0, sum(size), sum(size))
  b <- numeric(sum(size))
  for (i in seq_len(nb)) {
    di <- design[[i]]
    Xi <- di$X[match(shared, di$rows), , drop = FALSE]
    A[block[[i]], block[[i]]] <- crossprod(di$X)
    b[block[[i]]] <- crossprod(di$X, di$y)
    for (j in which(Q[i, ] != 0)) {
      dj <- design[[j]]
      k <- match(shared, dj$rows)
      A[block[[i]], block[[j]]] <- A[block[[i]], block[[j]]] +
        Q[i, j] * crossprod(Xi, dj$X[k, , drop = FALSE])
      b[block[[i]]] <- b[block[[i]]] + Q[i, j] * crossprod(Xi, dj$y[k])
    }
  }
  # Columns differ greatly in scale (intercept against lags).
  d <- 1 / sqrt(diag(A))
  theta <- d * solve(A * tcrossprod(d), d * b)
  lapply(seq_len(nb), function(i) {
    th <- theta[block[[i]]]
    m <- design[[i]]$centre # undo centring
    c(m + th[1] - m * sum(th[-1]), th[-1])
  })
}

# Regression of x[t] on 1, x[t - 1], ..., x[t - p] within the segment after
# `start`, centred for numerical stability.
ar_design <- function(x, start, order) {
  seg <- x[(start + 1):length(x)]
  m <- length(seg)
  centre <- mean(seg)
  seg <- seg - centre
  p <- min(order, max(0, floor((m - 2) / 3)))
  repeat {
    k <- seq_len(m - p) + p
    X <- cbind(rep(1, m - p), if (p > 0) matrix(seg[outer(k, seq_len(p), "-")], m - p))
    if (p == 0) break
    fit <- qr(X)
    if (max(abs(seg)) > 1e-10 * abs(centre) && fit$rank == p + 1 &&
        is_stationary(qr.coef(fit, seg[k])[-1])) break
    p <- p - 1
  }
  list(X = X, y = seg[k], rows = start + k, centre = centre)
}

# Do autoregressive coefficients give a stationary process?
is_stationary <- function(phi) {
  !length(phi) || all(Mod(polyroot(c(1, -phi))) > 1)
}
is_stationary_fit <- function(coefs) {
  all(vapply(coefs, function(a) is_stationary(a[-1]), logical(1)))
}

forecast_ar <- function(YB, coefs, h) {
  n <- nrow(YB)
  out <- vapply(seq_along(coefs), function(i) {
    x <- YB[, i]
    cf <- coefs[[i]]
    for (t in n + seq_len(h)) x[t] <- cf[1] + sum(cf[-1] * x[t - seq_along(cf[-1])])
    x[n + seq_len(h)]
  }, numeric(h))
  matrix(out, nrow = h)
}

validate_lambda <- function(Y, hierarchy, h, order, detect, grid, n_origins) {
  check_lambda(grid, length(grid))
  n <- nrow(Y)
  origins <- n - h * seq_len(n_origins)
  origins <- origins[origins >= max(20, n / 2)]
  if (!length(origins)) {
    warning("Too few observations to choose `lambda`; using 0.", call. = FALSE)
    return(data.frame(lambda = 0, loss = 0))
  }
  H <- H_from_S(hierarchy$S)
  bottom <- seq_len(hierarchy$nb)
  loss <- numeric(length(grid))
  for (o in origins) {
    past <- Y[seq_len(o), , drop = FALSE]
    taus <- detect(past)
    scale <- apply(past, 2, noise_variance)
    scale[scale == 0] <- 1
    actual <- Y[o + seq_len(h), , drop = FALSE]
    YB <- past[, bottom, drop = FALSE]
    for (g in seq_along(grid)) {
      fit <- structured_ar(YB, H, taus, order, rep(grid[g], nrow(H)))
      e <- actual - reconcile(forecast_ar(YB, fit, h), hierarchy$S)
      loss[g] <- loss[g] + mean(colMeans(e^2) / scale) / length(origins)
    }
  }
  data.frame(lambda = grid, loss = loss)
}
