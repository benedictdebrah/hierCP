#' @importFrom ggplot2 .data
NULL

#' Plot hierarchy structure (rows of S)
#' @param hierarchy Object from [new_hierarchy()].
#' @return A ggplot object.
#' @examples
#' plot_hierarchy(new_hierarchy(rbind(diag(2), 1), c(1, 1, 0)))
#' @export
plot_hierarchy <- function(hierarchy) {
  S <- hierarchy$S
  df <- data.frame(row=rep(seq_len(nrow(S)), times=ncol(S)),
                   col=rep(seq_len(ncol(S)), each=nrow(S)),
                   val=as.vector(S))
  ggplot2::ggplot(df, ggplot2::aes(x=.data$col, y=.data$row, fill=.data$val)) +
    ggplot2::geom_tile() +
    ggplot2::theme_minimal() +
    ggplot2::labs(x="Bottom series", y="All series (rows of S)", title="Summing matrix S (structure)")
}

#' Plot a series with detected changepoints
#' @param x Numeric vector.
#' @param tau Changepoints.
#' @param title Plot title.
#' @return A ggplot object.
#' @examples
#' plot_series_cps(c(1, 2, 1, 8, 9, 8), tau = 3)
#' @export
plot_series_cps <- function(x, tau, title="Series with changepoints") {
  df <- data.frame(t=seq_along(x), y=x)
  g <- ggplot2::ggplot(df, ggplot2::aes(x=.data$t, y=.data$y)) +
    ggplot2::geom_line() +
    ggplot2::theme_minimal() + ggplot2::labs(title=title, x="t", y="y")
  if (length(tau)) {
    for (cp in tau) g <- g + ggplot2::geom_vline(xintercept=cp, linetype="dashed")
  }
  g
}
