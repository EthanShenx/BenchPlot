# Rebuild high-resolution transparent PNGs from the unchanged vendored SVGs.
# Run from the repository root; requires png and rsvg (build-time only).
catalogue <- utils::read.csv("inst/icons/catalog.csv", stringsAsFactors = FALSE)
dir.create("inst/icons/png", showWarnings = FALSE)
for (name in catalogue$name) {
  source <- file.path("inst/icons/svg", paste0(name, ".svg"))
  pixels <- png::readPNG(rsvg::rsvg_png(source, width = 960))
  if (dim(pixels)[1] > 960) pixels <- png::readPNG(rsvg::rsvg_png(source, height = 960))
  height <- dim(pixels)[1]
  width <- dim(pixels)[2]
  canvas <- array(0, c(1024, 1024, 4))
  rows <- floor((1024 - height) / 2) + seq_len(height)
  columns <- floor((1024 - width) / 2) + seq_len(width)
  if (length(dim(pixels)) == 2L) pixels <- array(rep(pixels, 3), c(height, width, 3))
  channels <- dim(pixels)[3]
  canvas[rows, columns, seq_len(channels)] <- pixels
  if (channels == 3L) canvas[rows, columns, 4] <- 1
  png::writePNG(canvas, file.path("inst/icons/png", paste0(name, ".png")))
}

# Catalogue previews: checkerboards are drawn only here, never into the assets.
dir.create("man/figures", showWarnings = FALSE)
for (format in c("png", "pdf", "svg")) {
  path <- paste0("man/figures/language-icons.", format)
  switch(format,
    png = grDevices::png(path, width = 144, height = 136, units = "mm", res = 180, type = "cairo"),
    pdf = grDevices::cairo_pdf(path, width = 144 / 25.4, height = 136 / 25.4),
    svg = svglite::svglite(path, width = 144 / 25.4, height = 136 / 25.4))
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "white", col = NA))
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(4, 4)))
  for (i in seq_len(nrow(catalogue))) {
    grid::pushViewport(grid::viewport(layout.pos.row = ceiling(i / 4),
                                      layout.pos.col = (i - 1) %% 4 + 1))
    grid::grid.text(catalogue$label[i], y = .1,
                    gp = grid::gpar(fontfamily = "Helvetica", fontsize = 9))
    grid::pushViewport(grid::viewport(y = .58, width = grid::unit(24, "mm"),
                                      height = grid::unit(24, "mm")))
    for (row in 0:7) for (column in 0:7) {
      grid::grid.rect(x = (column + .5) / 8, y = (row + .5) / 8, width = 1 / 8,
                      height = 1 / 8, gp = grid::gpar(col = NA,
                        fill = if ((row + column) %% 2) "#EEEEEE" else "white"))
    }
    grid::grid.raster(png::readPNG(file.path("inst/icons/png", paste0(catalogue$name[i], ".png")),
                                  native = TRUE))
    grid::popViewport(2)
  }
  grid::popViewport()
  grDevices::dev.off()
}
