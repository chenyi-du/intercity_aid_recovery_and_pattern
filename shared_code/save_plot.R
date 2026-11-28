save_plot <- function(plot, name, w, h) {
  ggsave(paste0(name, '.png'), plot, width = w, height = h, units = 'mm', dpi = 600,
         device = ragg::agg_png, bg = 'white')
  knitr::include_graphics(paste0(name, '.png'))
}
