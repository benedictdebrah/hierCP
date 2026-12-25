#' @rdname detect_hierarchical
#' @export
detect_cp_bottomup <- function(Y, hierarchy, eta = 0, w = NULL,
                               soft_aggregate_window = 5,
                               cost = c("mean", "gaussian"), min_seg_len = NULL) {
  warn_window(w)
  detect_sequential(Y, hierarchy, eta, soft_aggregate_window, match.arg(cost),
                    min_seg_len, order = "bottomup")
}
