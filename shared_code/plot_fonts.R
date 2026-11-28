manuscript_font <- function() {
  plot_family <- if ("Arial" %in% systemfonts::system_fonts()$family) "Arial" else if ("DejaVu Sans" %in% systemfonts::system_fonts()$family) "DejaVu Sans" else "sans"
  if (.Platform$OS.type == "windows" && plot_family == "Arial") {
    grDevices::windowsFonts(Arial = grDevices::windowsFont("Arial"))
  }
  plot_family
}
