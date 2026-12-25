# Internal argument checks.

check_series <- function(x, arg = "x") {
  if (!is.numeric(x) || length(x) == 0L) {
    stop(sprintf("`%s` must be a non-empty numeric vector.", arg), call. = FALSE)
  }
  if (any(!is.finite(x))) {
    stop(sprintf("`%s` must not contain missing or infinite values.", arg),
         call. = FALSE)
  }
  as.numeric(x)
}

check_Y <- function(Y, p = NULL) {
  if (is.data.frame(Y)) Y <- as.matrix(Y)
  if (!is.matrix(Y) || !is.numeric(Y) || nrow(Y) == 0L) {
    stop("`Y` must be a numeric matrix with one column per series.", call. = FALSE)
  }
  if (any(!is.finite(Y))) {
    stop("`Y` must not contain missing or infinite values.", call. = FALSE)
  }
  if (!is.null(p) && ncol(Y) != p) {
    stop(sprintf("`Y` has %d columns but the hierarchy has %d series.", ncol(Y), p),
         call. = FALSE)
  }
  Y
}

check_horizon <- function(h) {
  if (!is.numeric(h) || length(h) != 1L || !is.finite(h) || h < 1 || h %% 1 != 0) {
    stop("`h` must be a single positive integer.", call. = FALSE)
  }
  as.integer(h)
}

warn_window <- function(w) {
  if (!is.null(w)) {
    warning("`w` is deprecated and ignored: detection is now exact.", call. = FALSE)
  }
}

cost_function <- function(cost) {
  switch(cost, mean = segment_cost_mean, gaussian = segment_cost_gaussian,
         trend = segment_cost_trend)
}

# Name of a built-in cost function, or NULL.
cost_name <- function(cost_fun) {
  for (cost in c("mean", "gaussian", "trend")) {
    if (identical(cost_fun, cost_function(cost))) return(cost)
  }
  NULL
}

default_min_seg_len <- function(cost) if (identical(cost, "mean")) 1L else 5L

check_non_negative <- function(x, arg) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0) {
    stop(sprintf("`%s` must be a single non-negative number.", arg), call. = FALSE)
  }
}
