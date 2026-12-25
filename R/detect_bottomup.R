#' @rdname detect_hierarchical
#' @export
detect_cp_bottomup <- function(Y, hierarchy, eta = 1, w = NULL,
                               soft_aggregate_window = 5,
                               cost = c("mean", "gaussian", "trend"), min_seg_len = NULL,
                               inheritance = c("none", "soft", "strict"),
                               align_cap = 5, betas = NULL) {
  warn_window(w)
  detect_sequential(Y, hierarchy, eta, soft_aggregate_window, match.arg(cost),
                    min_seg_len, match.arg(inheritance), align_cap, betas,
                    direction = "bottomup")
}
