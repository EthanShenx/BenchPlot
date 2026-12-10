# Run explicitly from the source package inst/icons directory.
# Requires png and rsvg; writes only derived PNGs in its png subdirectory.
# Rebuild high-resolution transparent PNGs from the unchanged vendored SVGs.
catalogue <- utils::read.csv("catalog.csv", stringsAsFactors = FALSE)
dir.create("png", showWarnings = FALSE)
for (name in catalogue$name) {
  source <- file.path("svg", paste0(name, ".svg"))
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
  png::writePNG(canvas, file.path("png", paste0(name, ".png")))
}
