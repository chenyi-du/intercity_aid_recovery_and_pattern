# Interval caps
fixed_errorbar <- function(mapping, ...) {
  geom <- ggplot2::ggproto(NULL, ggplot2::GeomLinerange,
    draw_panel = function(data, panel_params, coord, ...) {
      if (!nrow(data)) return(grid::nullGrob())
      d <- coord$transform(data, panel_params)
      x <- grid::unit(d$x, "native")
      low <- grid::unit(d$ymin, "native")
      high <- grid::unit(d$ymax, "native")
      half <- grid::unit(0.75, "mm")
      pen <- grid::gpar(col=scales::alpha(d$colour, d$alpha),
                        lwd=d$linewidth * ggplot2::.pt, lineend="butt")
      grid::grobTree(grid::segmentsGrob(x, low, x, high, gp=pen),
                     grid::segmentsGrob(x-half, low, x+half, low, gp=pen),
                     grid::segmentsGrob(x-half, high, x+half, high, gp=pen))
    })
  ggplot2::layer(geom=geom, stat="identity", position="identity",
                 mapping=mapping, params=list(...), inherit.aes=TRUE)
}
