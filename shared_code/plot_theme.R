theme_paper <- function(plot_family) {
  theme_classic(base_family = plot_family, base_size = 6) +
    theme(axis.text=element_text(size=6), axis.title=element_text(size=6),
      text = element_text(family = plot_family, colour = "black"),
      axis.line = element_line(linewidth = 0.35, colour = "black"),
      axis.ticks = element_line(linewidth = 0.35, colour = "black"),
      axis.ticks.length = grid::unit(1.2, "mm"),
      plot.title = element_text(size = 6, face = "plain", hjust = .5, margin = margin(b = 2.5)),
      plot.tag = element_text(size = 6, face = "bold"), plot.tag.position = c(-.08, 1.10),
      plot.margin = margin(7, 5, 3, 5), legend.position = "none", panel.grid = element_blank())
}
