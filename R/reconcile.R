#' Check that forecasts are coherent
#' @param ytilde Matrix of forecasts, one row per horizon and one column per
#'   series, bottom series first.
#' @param S Summing matrix.
#' @param tol Tolerance relative to the largest absolute forecast.
#' @return `TRUE` if every series equals the sum of its bottom series.
#' @examples
#' S <- rbind(diag(2), 1)
#' coherence_ok(rbind(c(1, 2, 3)), S)
#' @export
coherence_ok <- function(ytilde, S, tol = 1e-8) {
  ytilde <- unname(as.matrix(ytilde))
  gap <- ytilde[, seq_len(ncol(S)), drop = FALSE] %*% t(unname(S)) - ytilde
  all(abs(gap) <= tol * max(abs(ytilde)))
}

#' Reconcile forecasts
#'
#' Adjusts base forecasts so that aggregates equal the sums of their components.
#'
#' `reconcile()` is the bottom-up method, which uses only bottom-level forecasts.
#' The other methods use base forecasts of *all* series and return
#' `S (S' W^{-1} S)^{-1} S' W^{-1} yhat`, where `W` is
#' \describe{
#'   \item{`"ols"`}{the identity;}
#'   \item{`"wls_struct"`}{diagonal, the row sums of `S`;}
#'   \item{`"wls_var"`}{diagonal, the residual variances;}
#'   \item{`"mint_shrink"`}{the residual covariance matrix with correlations
#'     shrunk towards 0, by the intensity of Schaefer and Strimmer (2005).}
#' }
#' The result is computed in an equivalent form that does not invert `W`.
#'
#' Residuals should be one-step-ahead errors, not centred. Missing values are
#' allowed, for example before the last changepoint of a series. Variances then
#' use all residuals of each series, and correlations the rows without missing
#' values. With fewer than 4 such rows correlations are set to 0, with a warning.
#'
#' @param yhatB Matrix (horizon x bottom series) of bottom-level forecasts.
#' @param yhat Matrix (horizon x all series) of base forecasts, in the order of
#'   the rows of `S`.
#' @param S Summing matrix, bottom series first.
#' @param method One of the methods above, or `"bu"` for bottom-up.
#' @param residuals Matrix (time x all series) of residuals, needed for
#'   `"wls_var"` and `"mint_shrink"`.
#' @return Matrix (horizon x all series) of coherent forecasts. For
#'   `"mint_shrink"`, attribute `"shrinkage"` holds the intensity.
#' @references
#' Hyndman, R. J., Ahmed, R. A., Athanasopoulos, G. and Shang, H. L. (2011).
#' Optimal combination forecasts for hierarchical time series. *Computational
#' Statistics & Data Analysis*, 55(9), 2579-2589.
#' \doi{10.1016/j.csda.2011.03.006}
#'
#' Schaefer, J. and Strimmer, K. (2005). A shrinkage approach to large-scale
#' covariance matrix estimation and implications for functional genomics.
#' *Statistical Applications in Genetics and Molecular Biology*, 4(1), article 32.
#' \doi{10.2202/1544-6115.1175}
#'
#' Wickramasuriya, S. L., Athanasopoulos, G. and Hyndman, R. J. (2019). Optimal
#' forecast reconciliation for hierarchical and grouped time series through
#' trace minimization. *Journal of the American Statistical Association*,
#' 114(526), 804-819. \doi{10.1080/01621459.2018.1448825}
#' @examples
#' S <- rbind(diag(3), 1)
#' reconcile(rbind(c(1, 2, 3)), S)
#' reconcile_ols(rbind(c(1, 2, 3, 10)), S)
#' set.seed(1)
#' e <- matrix(rnorm(120), 40)
#' reconcile_forecasts(rbind(c(1, 2, 3, 10)), S, "mint_shrink",
#'                     residuals = cbind(e, rowSums(e) + rnorm(40)))
#' @name reconcile
NULL

#' @rdname reconcile
#' @export
reconcile <- function(yhatB, S) {
  yhatB <- as.matrix(yhatB)
  if (ncol(yhatB) != ncol(S)) {
    stop("`yhatB` must have one column per bottom series.", call. = FALSE)
  }
  yhatB %*% t(S)
}

#' @rdname reconcile
#' @export
reconcile_ols <- function(yhat, S) reconcile_forecasts(yhat, S, "ols")

#' @rdname reconcile
#' @export
reconcile_forecasts <- function(yhat, S,
                                method = c("bu", "ols", "wls_struct", "wls_var",
                                           "mint_shrink"),
                                residuals = NULL) {
  method <- match.arg(method)
  yhat <- as.matrix(yhat)
  if (ncol(yhat) != nrow(S)) {
    stop("`yhat` must have one column for every series (all rows of `S`), ",
         "not only the bottom series. Use reconcile() for bottom-up forecasts.",
         call. = FALSE)
  }
  nb <- ncol(S)
  if (method == "bu") return(reconcile(yhat[, seq_len(nb), drop = FALSE], S))
  if (nrow(S) == nb) return(yhat)

  shrinkage <- NULL
  W <- switch(method,
    ols = diag(nrow(S)),
    wls_struct = diag(rowSums(S)),
    wls_var = diag(residual_variance(residuals, nrow(S))),
    mint_shrink = {
      cv <- shrink_covariance(residuals, nrow(S))
      shrinkage <- cv$intensity
      cv$W
    }
  )
  out <- project_coherent(yhat, S, W)
  attr(out, "shrinkage") <- shrinkage
  out
}

# With C = [-H, I], coherent forecasts satisfy C y = 0 and the GLS projection is
# y - W C' (C W C')^{-1} C y.
project_coherent <- function(yhat, S, W) {
  H <- H_from_S(S)
  C <- cbind(-H, diag(nrow(H)))
  WC <- W %*% t(C)
  adj <- WC %*% solve(C %*% WC, C %*% t(yhat))
  out <- yhat - t(adj)
  nb <- ncol(S)
  # Remove rounding error by summing the reconciled bottom forecasts.
  out[, ] <- out[, seq_len(nb), drop = FALSE] %*% t(S)
  out
}

check_residuals <- function(residuals, p) {
  if (is.null(residuals)) stop("`residuals` are required for this method.", call. = FALSE)
  residuals <- as.matrix(residuals)
  if (!is.numeric(residuals) || ncol(residuals) != p) {
    stop("`residuals` must have one column for every series.", call. = FALSE)
  }
  if (any(colSums(is.finite(residuals)) < 2)) {
    stop("Every series needs at least 2 residuals.", call. = FALSE)
  }
  residuals
}

residual_variance <- function(residuals, p) {
  v <- colMeans(check_residuals(residuals, p)^2, na.rm = TRUE)
  if (max(v) == 0) return(rep(1, p))
  pmax(v, 1e-8 * max(v)) # series fitted perfectly
}

shrink_covariance <- function(residuals, p) {
  v <- residual_variance(residuals, p)
  complete <- residuals[stats::complete.cases(residuals), , drop = FALSE]
  n <- nrow(complete)
  R <- diag(p)
  intensity <- 1
  if (n < 4) {
    warning("Too few common residuals to estimate correlations; using variances only.",
            call. = FALSE)
  } else {
    z <- complete / rep(sqrt(colMeans(complete^2)), each = n)
    z[!is.finite(z)] <- 0
    r <- crossprod(z) / n
    var_r <- (crossprod(z^2) - crossprod(z)^2 / n) / (n * (n - 1))
    off <- row(r) != col(r)
    denom <- sum(r[off]^2)
    intensity <- if (denom > 0) min(1, max(0, sum(var_r[off]) / denom)) else 1
    R[off] <- (1 - intensity) * r[off]
  }
  list(W = R * tcrossprod(sqrt(v)), intensity = intensity)
}
