# Run from the repository root with the current BenchPlot version installed.
library(BenchPlot)
source(system.file("examples", "variations.R", package = "BenchPlot", mustWork = TRUE))
dir.create("man/figures", showWarnings = FALSE, recursive = TRUE)

# Draw each comparison with its own intrinsic dimensions, preserving font sizes.
selected <- commandArgs(trailingOnly = TRUE)
if (!length(selected)) selected <- names(variations)
stopifnot(all(selected %in% names(variations)))
for (name in selected) {
  panels <- lapply(variations[[name]], bench_grob)
  widths <- vapply(panels, function(g) g$layout_spec$w, numeric(1))
  heights <- vapply(panels, function(g) g$layout_spec$h, numeric(1))
  width <- max(widths) + 2
  height <- sum(heights + 6) + 1
  for (ext in c("png", "pdf", "svg")) {
    path <- paste0("man/figures/variation-", name, ".", ext)
    switch(ext,
      png = grDevices::png(path, width = width, height = height, units = "mm", res = 180, type = "cairo"),
      pdf = grDevices::cairo_pdf(path, width = width / 25.4, height = height / 25.4),
      svg = svglite::svglite(path, width = width / 25.4, height = height / 25.4))
    grid::grid.newpage()
    top <- 1
    for (i in seq_along(panels)) {
      grid::grid.text(names(panels)[i], x = grid::unit(1, "mm"),
                      y = grid::unit(1, "npc") - grid::unit(top + 1.8, "mm"),
                      just = "left", gp = grid::gpar(fontsize = 9, fontfamily = "Helvetica"))
      top <- top + 5
      grid::pushViewport(grid::viewport(
        x = grid::unit(1, "mm"), y = grid::unit(1, "npc") - grid::unit(top, "mm"),
        width = grid::unit(widths[i], "mm"), height = grid::unit(heights[i], "mm"),
        just = c("left", "top")))
      grid::grid.draw(panels[[i]])
      grid::popViewport()
      top <- top + heights[i] + 1
    }
    grDevices::dev.off()
  }
}
