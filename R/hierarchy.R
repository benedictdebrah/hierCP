#' Create a hierarchy object
#'
#' @param S Summing matrix (all series x bottom series) with non-negative
#'   entries. The bottom series must come first, so the first `ncol(S)` rows form
#'   an identity matrix.
#' @param levels Integer level of each row of `S`, 0 for the top. Aggregates must
#'   have a lower level than the series they contain.
#' @param series_names Optional distinct names of the series.
#' @return An object of class "hierCP_hierarchy".
#' @examples
#' new_hierarchy(rbind(diag(2), 1), levels = c(1, 1, 0), series_names = c("A", "B", "Total"))
#' @export
new_hierarchy <- function(S, levels, series_names = NULL) {
  if (!is.matrix(S) || !is.numeric(S) || any(!is.finite(S)) || any(S < 0)) {
    stop("`S` must be a numeric matrix with finite, non-negative entries.", call. = FALSE)
  }
  nb <- ncol(S)
  nt <- nrow(S)
  if (nb > nt || !all(S[seq_len(nb), ] == diag(nb))) {
    stop("The first ncol(S) rows of `S` must be the identity matrix (bottom series first).",
         call. = FALSE)
  }
  if (any(rowSums(S) == 0)) stop("Every row of `S` must include a series.", call. = FALSE)
  if (length(levels) != nt) stop("levels must have length n_total (nrow(S)).", call. = FALSE)
  if (anyNA(levels) || any(levels %% 1 != 0) || any(levels < 0)) {
    stop("`levels` must be non-negative integers.", call. = FALSE)
  }
  if (is.null(series_names)) series_names <- paste0("y", seq_len(nt))
  if (length(series_names) != nt || anyNA(series_names) || anyDuplicated(series_names)) {
    stop("`series_names` must be distinct names, one per series.", call. = FALSE)
  }
  levels <- as.integer(levels)
  within <- contains_matrix(S)
  proper <- within & !t(within)
  if (any(proper & outer(levels, levels, "<="))) {
    stop("Aggregates must have a lower level than the series they contain.", call. = FALSE)
  }
  structure(
    list(S = S, nb = nb, nt = nt, levels = levels, names = as.character(series_names)),
    class = "hierCP_hierarchy"
  )
}

# [i, j] is TRUE if every bottom series of i also belongs to j.
contains_matrix <- function(S) {
  B <- (S != 0) * 1
  tcrossprod(B) == rowSums(B)
}

#' Upper rows of the summing matrix
#' @param S Summing matrix, bottom series first.
#' @return The rows of `S` below the bottom series; none if there are no upper
#'   series.
#' @examples
#' H_from_S(rbind(diag(2), 1))
#' @export
H_from_S <- function(S) {
  nb <- ncol(S)
  nt <- nrow(S)
  if (nb > nt) {
    stop("S must have at least as many rows (all series) as columns (bottom series).",
         call. = FALSE)
  }
  S[seq_len(nt - nb) + nb, , drop = FALSE]
}

#' Parents and children of each series
#'
#' The parents of a series are the smallest aggregates that contain it, whatever
#' the difference in level, so unbalanced hierarchies are supported. In grouped
#' structures a series can have several parents.
#'
#' @param hierarchy Object from [new_hierarchy()].
#' @return List with `parents` and `children`, each a list of indices per series.
#' @examples
#' get_parent_child_map(new_hierarchy(rbind(diag(2), 1), c(1, 1, 0)))
#' @export
get_parent_child_map <- function(hierarchy) {
  levels <- hierarchy$levels
  above <- contains_matrix(hierarchy$S) & outer(levels, levels, ">")
  indirect <- (above %*% above) > 0
  direct <- above & !indirect
  idx <- seq_len(hierarchy$nt)
  list(
    parents = lapply(idx, function(i) unname(which(direct[i, ]))),
    children = lapply(idx, function(i) unname(which(direct[, i])))
  )
}
