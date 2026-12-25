# Draws man/figures/seatbelts.png for the README. Run from the repository root:
#   Rscript data-raw/readme_figure.R
library(hierCP)
library(ggplot2)
bottom <- matrix(Seatbelts[, c("drivers", "front", "rear")], ncol = 3)
hier <- new_hierarchy(rbind(diag(3), c(1, 1, 0), 1), c(2, 2, 2, 1, 0))
Y <- bottom %*% t(hier$S)
penalty <- function(x) cp_penalty(x, "trend", autocorrelation = TRUE)
adjusted <- deseasonalise(Y, 12, hier, cost = "trend", betas = penalty)$adjusted
taus <- detect_cp_independent(adjusted, cost = "trend", betas = penalty)
dates <- seq(as.Date("1969-01-01"), by = "month", length.out = nrow(Y))

panels <- c("Front seats (law applied)", "Rear seats (law did not apply)")
series <- c(4, 3)
points <- do.call(rbind, lapply(1:2, function(i) {
  data.frame(panel = panels[i], date = dates, y = adjusted[, series[i]])
}))
changes <- do.call(rbind, lapply(1:2, function(i) {
  data.frame(panel = panels[i], date = dates[taus[[series[i]]] + 1])
}))
label <- data.frame(panel = panels[1], date = as.Date("1983-02-01"), y = 3300)
p <- ggplot(points, aes(date, y)) +
  geom_vline(data = changes, aes(xintercept = date), linetype = "dashed", colour = "#666666") +
  geom_line(colour = "#257de0", linewidth = 0.6) +
  geom_text(data = label, label = "Seat belt law ", hjust = 1, size = 3.5, colour = "#191919") +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  expand_limits(y = 0) +
  labs(x = NULL, y = "Casualties per month",
       title = "Front-seat casualties fell when the law began; rear-seat casualties did not",
       subtitle = "Great Britain, seasonal pattern removed. Dashed lines: changes found by hierCP.") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), strip.text = element_text(hjust = 0, face = "bold"),
        plot.title = element_text(size = 12), plot.background = element_rect(fill = "white", colour = NA))
ggsave("man/figures/seatbelts.png", p, width = 7.5, height = 4.6, dpi = 160)
